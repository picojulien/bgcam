type tracker
external create : string -> string -> tracker = "bgcam_holistic_create"
external run : tracker -> Ffi.bytes8 -> int * int -> int -> Ffi.floats -> unit = "bgcam_holistic_run"
external close : tracker -> unit = "bgcam_holistic_close"

let init () =
  let lib, model = Models.holistic () in
  create lib model

(* Les groupes sont rangés comme dans holistic_stubs.c. Les points du
   visage et des mains sont facultatifs, indépendamment de la pose. *)
type t = {
  tracker : tracker;
  data : Ffi.floats;
  raw : Ffi.floats;
  mutable stamp : int;
}

let start () =
  let data = Ffi.floats (553 * 3) in
  Bigarray.Array1.fill data 0.;
  { tracker = init (); data; raw = Ffi.floats (553 * 3); stamp = -1 }

let stop t = close t.tracker

(* Le score de visibilité chute près du bord, même si MediaPipe estime
   encore la position du coude. Garder le segment qui sort du cadre. *)
let arm_point raw i =
  let j = 3 * i in
  let x = raw.{j} and y = raw.{j+1} and confidence = raw.{j+2} in
  let in_range x y = Float.abs x < 2. && Float.abs y < 2. in
  if confidence > 0.45 && in_range x y then Some (x,y,confidence)
  else if (i <> 13 && i <> 14) || not (in_range x y) || confidence <= 0.
  then None
  else
    let j = 3 * (i-2) in
    let sx = raw.{j} and sy = raw.{j+1} in
    if raw.{j+2} <= 0.45 || sx < 0. || sx > 1. || sy < 0. || sy > 1.
    then None
    else if x < 0. || x > 1. || y < 0. || y > 1. then Some (x,y,0.46)
    else if confidence < 0.12 || Float.min (Float.min x (1. -. x)) (Float.min y (1. -. y)) > 0.06
    then None
    else
      let dx = x -. sx and dy = y -. sy in
      let reach start delta =
        if delta > 0. then (1.025 -. start) /. delta
        else if delta < 0. then (-0.025 -. start) /. delta
        else infinity
      in
      let k = Float.min (reach sx dx) (reach sy dy) in
      if k <= 1.5 then Some (sx +. k *. dx,sy +. k *. dy,0.46) else None

let detect t (img : Img.t) =
  let stamp = max (t.stamp + 1) (int_of_float (Unix.gettimeofday () *. 1000.)) in
  run t.tracker img.d (img.w, img.h) stamp t.raw;
  (* Amortir le bruit des petits déplacements sans laisser de silhouette
     en cas de perte du suivi, ni interpoler une reprise après une pause. *)
  for i = 0 to 552 do
    let j = 3*i in
    match arm_point t.raw i with
    | Some (x,y,v) ->
      let dx = x -. t.data.{j} and dy = y -. t.data.{j+1} in
      let k =
        if stamp - t.stamp > 150 || t.data.{j+2} = 0. then 1.
        else Float.min 1. (0.46 +. 36. *. sqrt (dx *. dx +. dy *. dy))
      in
      t.data.{j} <- t.data.{j} +. k *. dx;
      t.data.{j+1} <- t.data.{j+1} +. k *. dy;
      t.data.{j+2} <- v
    | None ->
        t.data.{j} <- 0.;
        t.data.{j+1} <- 0.;
        t.data.{j+2} <- 0.
  done;
  t.stamp <- stamp

let add (x,y) (u,v) = x +. u, y +. v
let sub (x,y) (u,v) = x -. u, y -. v
let mul k (x,y) = k *. x, k *. y
let lerp a b k = add a (mul k (sub b a))
let mid a b = lerp a b 0.5
let norm (x,y) = sqrt (x *. x +. y *. y)
let dist a b = norm (sub a b)
let unit a = mul (1. /. Float.max 0.001 (norm a)) a
let perp (x,y) = -.y, x
let clamp a b x = Float.max a (Float.min b x)

let ink = 0x132234
let ivory = 0xfff4d6
let shade = 0xb9c4c6
let aqua = 0x49f8eb

(* Capsules anticrénelées. Limiter le parcours de chaque ligne à la
   portion du segment qui peut effectivement la toucher. *)
let stroke (img : Img.t) color radius (x,y) (u,v) =
  let dx = u -. x and dy = v -. y in
  let inv = 1. /. Float.max 1e-8 (dx *. dx +. dy *. dy) in
  let r = radius +. 0.5 in
  let r2 = r *. r in
  let red = color lsr 16 and green = color lsr 8 land 255 and blue = color land 255 in
  for j = max 0 (int_of_float (Float.min y v -. r)) to min (img.h-1) (int_of_float (Float.max y v +. r)) do
    let py = float j -. y in
    let lo,hi =
      if Float.abs dy < 1. then Float.min x u, Float.max x u
      else
        let at d = x +. dx *. clamp 0. 1. (d /. dy) in
        let a = at (py -. r) and b = at (py +. r) in
        Float.min a b, Float.max a b
    in
    for i = max 0 (int_of_float (lo -. r)) to min (img.w-1) (int_of_float (hi +. r)) do
      let px = float i -. x in
      let k = clamp 0. 1. ((px *. dx +. py *. dy) *. inv) in
      let a = px -. k *. dx and b = py -. k *. dy in
      let d2 = a *. a +. b *. b in
      if d2 < r2 then (
        let p = (j * img.w + i) * 3 in
        let f = min 256 (int_of_float ((r -. sqrt d2) *. 256.)) in
        let set q c =
          let old = Img.get img.d q in
          Img.set img.d q (old + (((c-old)*f) asr 8))
        in
        set p red; set (p+1) green; set (p+2) blue)
    done
  done

let visible t i =
  let d = t.data in
  d.{3*i+2} > 0.45 && Float.abs d.{3*i} < 2. && Float.abs d.{3*i+1} < 2.

let point t (img : Img.t) i =
  t.data.{3*i} *. float img.w, t.data.{3*i+1} *. float img.h

let draw t (img : Img.t) =
  let visible = visible t and pt = point t img in
  let line = stroke img in
  let dot c r a = line c r a a in
  let shoulders = mid (pt 11) (pt 12) in
  let span = clamp 26. (float img.w *. 0.94) (dist (pt 11) (pt 12)) in
  let width = Float.max 1.3 (span *. 0.026) in
  let outlined r a b =
    line ink (r +. Float.max 0.85 (r *. 0.25)) a b;
    line ivory r a b
  in
  let bone r a b =
    let l = lerp a b 0.055 and h = lerp a b 0.945 in
    let paint c edge =
      line c (r +. edge) l h;
      dot c (r *. 1.42 +. edge) l; dot c (r *. 1.42 +. edge) h
    in
    paint ink (Float.max 0.85 (r *. 0.23)); paint ivory 0.
  in
  let pair r a b =
    let side = mul (r *. 0.95) (perp (unit (sub b a))) in
    List.iter (fun k ->
        bone (r *. 0.56) (add a (mul k side)) (add b (mul (0.65 *. k) side))) [-1.;1.]
  in
  let torso = visible 11 && visible 12 in
  let axis = unit (sub (pt 11) (pt 12)) in
  let hips = mid (pt 23) (pt 24) in
  let bottom =
    if visible 23 && visible 24 then hips
    else add shoulders (mul (1.32 *. span) (perp axis))
  in
  if torso then (
    let trunk a b = add (lerp shoulders bottom b) (mul (a *. span) axis) in
    let spine = trunk 0. 0. in
    outlined (width *. 0.95) spine bottom;
    for i = 0 to 14 do
      let p = float i /. 15. in
      outlined (width *. 0.82) (trunk (-0.028) p) (trunk 0.028 p)
    done;
    if visible 23 && visible 24 then (
      List.iter (fun i ->
        let top = add (pt i) (mul (-0.12 *. span) (perp axis)) in
        bone (width *. 1.7) top (pt i);
        bone (width *. 1.35) (pt i) (trunk 0. 1.06);
        bone width top (trunk 0. 0.91)) [23;24]);
    (* Les arcs costaux relient les flancs au sternum. *)
    for i = 0 to 6 do
      let f = float i /. 6. in
      let h = 0.08 +. f *. 0.43 in
      let reach = 0.28 +. 0.076 *. sin (f *. Float.pi) in
      List.iter (fun sign ->
        let path c r =
          let prev = ref (trunk 0. (h +. 0.03)) in
          for j = 1 to 12 do
            let k = float j /. 12. in
            let q = trunk (sign *. reach *. sin (k *. 1.86))
              (h +. 0.03 -. 0.065 *. sin (k *. Float.pi) +. 0.022 *. k) in
            line c r !prev q; prev := q
          done
        in
        path ink (width *. 0.84 +. 0.65); path ivory (width *. 0.68)) [-1.;1.]
    done;
    outlined (width *. 1.12) (trunk 0. 0.02) (trunk 0. 0.41);
    List.iter (fun i ->
      let bend = add (lerp spine (pt i) 0.52) (mul (-0.045 *. span) (perp axis)) in
      outlined width spine bend;
      bone width bend (pt i)) [11;12]);
  for k = 0 to 1 do
    let link i j f r =
      if visible (i+k) && visible (j+k) then f (width *. r) (pt (i+k)) (pt (j+k))
    in
    link 23 25 bone 1.32; link 25 27 pair 1.22;
    link 27 29 bone 0.8; link 29 31 bone 0.87; link 27 31 bone 0.63
  done;
  (* Crâne dans le repère des yeux. Les iris, les paupières et l'ouverture
     de la bouche suivent le visage. De loin, utiliser la pose seule. *)
  let face i = pt (75+i) in
  let detailed = visible (75+263) && visible (75+33) in
  if detailed || (visible 0 && visible 2 && visible 5) then (
    let left,right =
      if detailed then mid (face 33) (face 133), mid (face 362) (face 263)
      else pt 5, pt 2
    in
    let center = mid left right in
    let base = if dist left right > 2. then unit (sub right left) else (1.,0.) in
    let down = perp base in
    let r = clamp 10. (float img.h *. 0.52)
      (if detailed then dist (face 10) (face 152) *. 0.425
       else Float.max (span *. 0.185) (dist left right *. 1.14)) in
    let at x y = add center (add (mul (x *. r) base) (mul (y *. r) down)) in
    if torso then (
      let chin = at 0. 0.74 in
      outlined (width *. 0.95) shoulders chin;
      let count = max 1 (min 7 (int_of_float (dist shoulders chin /. (width *. 1.7)))) in
      for i = 1 to count do
        let t = float i /. float count in
        let p = lerp shoulders chin t in
        let v = mul (width *. 0.74) (lerp axis base t) in
        outlined (width *. 0.72) (sub p v) (add p v)
      done);
    let jaw = if detailed then clamp 0. 0.42 (dist (face 13) (face 14) /. r) else 0. in
    let lower = 0.66 +. jaw in
    line ink (0.32 *. r) (at (-0.25) lower) (at 0.25 lower);
    line shade (0.27 *. r) (at (-0.25) lower) (at 0.25 lower);
    dot ink (r *. 0.946) (at 0. (-0.22));
    dot shade (r *. 0.89) (at 0. (-0.22));
    dot ivory (r *. 0.855) (at (-0.022) (-0.25));
    line ivory (0.21 *. r) (at (-0.54) 0.34) (at 0.54 0.34);
    let eye sign corner inner top bot iris =
      let p = at (0.397 *. sign) 0. in
      dot shade (0.328 *. r) (at (0.397 *. sign) 0.026);
      dot ink (0.30 *. r) p;
      let open_eye = not detailed || dist (face top) (face bot) > 0.135 *. dist (face corner) (face inner) in
      if open_eye then (
        let pupil =
          if detailed && visible (75+iris) then
            let offset = sub (face iris) (mid (face corner) (face inner)) in
            add p (mul (Float.min 1.65 (0.15 *. r /. Float.max 0.01 (norm offset))) offset)
          else p
        in
        dot aqua (0.122 *. r) pupil;
        dot 0xffffff (0.045 *. r) (add pupil (mul (-0.052 *. r) down)))
      else line aqua (0.029 *. r) (at (sign *. 0.24) 0.04) (at (sign *. 0.54) 0.04)
    in
    eye (-1.) 33 133 159 145 468; eye 1. 263 362 386 374 473;
    let nose = if detailed then face 1 else pt 0 in
    let nx,ny = sub nose center and bx,by = base in
    let shift = clamp (-0.15) 0.15 ((nx *. bx +. ny *. by) /. r) in
    List.iter (fun k -> line ink (0.053 *. r) (at shift 0.235) (at (shift +. k) 0.37)) [-0.08;0.08];
    line ink ((0.115 +. jaw *. 0.5) *. r) (at (-0.36) (0.62 +. jaw *. 0.5)) (at 0.36 (0.62 +. jaw *. 0.5));
    for i = -2 to 2 do
      let x = float i *. 0.162 in
      line ivory (0.068 *. r) (at x 0.49) (at x 0.534);
      line ivory (0.068 *. r) (at x (0.697 +. jaw)) (at x (0.74 +. jaw))
    done);
  (* Mains par-dessus le buste, chaque doigt part du carpe. *)
  for k = 0 to 1 do
    let hand = 33 + 21*k in
    let wrist = if visible hand then pt hand else pt (15+k) in
    if visible (11+k) && visible (13+k) then bone width (pt (11+k)) (pt (13+k));
    if visible (13+k) && (visible hand || visible (15+k)) then pair width (pt (13+k)) wrist;
    if visible hand then (
      let r = clamp 1. (width *. 0.82) (dist wrist (pt (hand+9)) *. 0.056) in
      for finger = 0 to 4 do
        let prev = ref wrist in
        for joint = 1 to 4 do
          let i = hand + 4*finger + joint in
          if visible i then (
            bone r !prev (pt i);
            prev := pt i)
        done
      done)
    else if visible (15+k) then
      List.iter (fun i -> if visible (i+k) then outlined (width *. 0.51) wrist (pt (i+k))) [17;19;21]
  done

let present t =
  let seen i = t.data.{i*3+2} > 0.45 in
  seen 0 || seen 11 || seen 12 || seen 75
