open Skeleton

let red = 0xc32a3c
let shadow = 0x7d192c
let light = 0xe94c51
let fur = 0xfff3df
let fur_shadow = 0xcbc8c0
let leather = 0x222634
let gold = 0xf0b855
let skin = 0xf4b48b

let draw tracker (img : Img.t) =
  let seen = visible tracker and pt = point tracker img in
  let line = stroke img in
  let disk c r p = line c r p p in
  let capsule c r a b =
    line ink (r +. Float.max 1. (r *. 0.10)) a b;
    line c r a b
  in
  (* Les manches et le manteau partagent le même aplat. Leur volume
     vient du profil de la manche, qui s'affine jusqu'au poignet. *)
  let sleeve radius a b first last =
    for i = 0 to 11 do
      let t = float i /. 12. and u = float (i + 1) /. 12. in
      let width = first +. (last -. first) *. ((t +. u) *. 0.5) in
      line red (radius *. width) (lerp a b t) (lerp a b u)
    done
  in
  let shoulders = seen 11 && seen 12 in
  let span = if shoulders then dist (pt 11) (pt 12) else float img.h *. 0.23 in
  let scale = clamp 24. (float img.w *. 0.85) span in
  let shoulder = mid (pt 11) (pt 12) in
  let across = if shoulders then unit (sub (pt 11) (pt 12)) else (1., 0.) in
  let hips =
    if seen 23 && seen 24 then mid (pt 23) (pt 24)
    else add shoulder (mul (1.14 *. scale) (perp across))
  in
  for side = 0 to 1 do
    let hip = 23 + side and knee = 25 + side and ankle = 27 + side in
    if seen knee && seen ankle then capsule shadow (0.092 *. scale) (pt knee) (pt ankle);
    if seen hip && seen knee then capsule red (0.114 *. scale) (pt hip) (pt knee);
    if seen ankle then (
      let toe = if seen (31+side) then pt (31+side) else pt ankle in
      capsule leather (0.10 *. scale) (pt ankle) toe;
      disk fur (0.102 *. scale) (lerp (pt ankle) (pt knee) (if seen knee then 0.11 else 0.)))
  done;
  if shoulders then (
    let top = lerp shoulder hips 0.22 and hem = lerp shoulder hips 0.82 in
    let panel color radius a b = line color (radius *. scale) a b in
    panel red 0.51 top hem;
    panel 0xcd3343 0.088 (add top (mul (-0.24 *. scale) across))
      (add (lerp top hem 0.59) (mul (-0.25 *. scale) across));
    let bar color radius reach center =
      panel color radius (add center (mul (-.reach *. scale) across)) (add center (mul (reach *. scale) across))
    in
    let low = lerp top hem 0.98 and belt = lerp top hem 0.77 in
    bar fur_shadow 0.076 0.38 low;
    bar fur 0.053 0.38 low;
    panel fur_shadow 0.065 shoulder low;
    panel fur 0.043 shoulder low;
    bar leather 0.10 0.435 belt;
    bar gold 0.095 0.068 belt;
    bar leather 0.048 0.047 belt;
    bar gold 0.018 0.066 belt;
    List.iter (fun p -> disk gold (0.025 *. scale) (lerp shoulder belt p)) [0.38;0.63]);
  for side = 0 to 1 do
    let elbow = 13+side and wrist = 15+side and upper = 11+side in
    let hand = 33+21*side in
    let cuff = if seen hand then Some (pt hand) else if seen wrist then Some (pt wrist) else None in
    if seen upper && seen elbow then sleeve scale (pt upper) (pt elbow) 0.163 0.132;
    Option.iter (fun wrist ->
      if seen elbow then sleeve scale (pt elbow) wrist 0.132 0.090;
      disk fur_shadow (0.102 *. scale) wrist;
      disk fur (0.088 *. scale) wrist;
      if seen (hand+9) then (
        let palm = lerp wrist (pt (hand+9)) 0.65 in
        let r = clamp 2. (0.075 *. scale) (dist wrist (pt (hand+9)) *. 0.27) in
        line leather (r *. 1.6) (lerp wrist palm 0.34) palm;
        for finger = 0 to 4 do
          for joint = 1 to 3 do
            let i = hand + 4*finger + joint in
            if seen i && seen (i+1) then line leather (r *. (0.5 -. 0.065 *. float joint)) (pt i) (pt (i+1))
          done
        done)
      else if seen elbow then
        let center = add wrist (mul (0.091 *. scale) (unit (sub wrist (pt elbow)))) in
        disk leather (0.074 *. scale) center
    ) cuff
  done;
  let face i = pt (75+i) in
  let detail = seen (75+33) && seen (75+263) in
  if detail || (seen 0 && seen 2 && seen 5) then (
    let left, right =
      if detail then mid (face 33) (face 133), mid (face 362) (face 263)
      else pt 5, pt 2
    in
    let center = mid left right in
    let axis = if dist left right > 2. then unit (sub right left) else (1.,0.) in
    let down = perp axis in
    let r = clamp 10. (float img.h *. 0.39)
      (if detail then dist (face 10) (face 152) *. 0.53
       else Float.max (scale *. 0.23) (dist left right *. 1.35)) in
    let at x y = add center (add (mul (x *. r) axis) (mul (y *. r) down)) in
    let blob c radius x y = disk c (radius *. r) (at x y) in
    let brush c radius x y u v = line c (radius *. r) (at x y) (at u v) in
    let jaw = if detail && seen (75+13) && seen (75+14) then clamp 0. 0.3 (dist (face 13) (face 14) /. r) else 0. in
    (* Oreilles, visage, barbe et moustache. *)
    List.iter (fun sign ->
      blob ink 0.23 (0.81 *. sign) 0.16;
      blob skin 0.18 (0.83 *. sign) 0.16) [-1.;1.];
    capsule skin (0.72 *. r) (at 0. (-0.32)) (at 0. 0.37);
    brush 0xffcb9e 0.54 (-0.10) (-0.32) (-0.10) 0.23;
    List.iter (fun sign ->
      blob 0xea9589 0.19 (0.53 *. sign) 0.25;
      blob 0xf6a79a 0.135 (0.55 *. sign) 0.22;
      blob 0xffcbb1 0.032 (0.60 *. sign) 0.19;
      blob fur_shadow 0.24 (0.64 *. sign) 0.43;
      blob fur_shadow 0.26 (0.48 *. sign) (0.73 +. jaw);
      blob fur 0.23 (0.63 *. sign) 0.38;
      blob fur 0.27 (0.47 *. sign) (0.65 +. jaw);
      blob fur 0.29 (0.28 *. sign) (0.86 +. jaw)) [-1.;1.];
    blob fur_shadow 0.36 0. (0.95 +. jaw);
    blob fur 0.34 0. (0.89 +. jaw);
    (* Courbe du sourire. L'ouverture suit la mâchoire. *)
    let last = ref (at (-0.25) 0.48) in
    for i = 1 to 16 do
      let x = float i /. 32. -. 0.25 in
      let arch = 1. -. (x /. 0.25) ** 2. in
      let point = at x (0.48 +. arch *. (0.14 +. 0.33 *. jaw)) in
      line 0x733848 ((0.026 +. arch *. (0.025 +. jaw *. 0.23)) *. r) !last point;
      last := point
    done;
    if jaw > 0.065 then
      brush 0xf89591 0.025 (-0.076) (0.64 +. 0.36 *. jaw) 0.076 (0.64 +. 0.36 *. jaw);
    List.iter (fun sign ->
      brush fur_shadow 0.102 (0.055 *. sign) 0.36 (0.32 *. sign) 0.44;
      brush fur 0.101 (0.06 *. sign) 0.323 (0.32 *. sign) 0.403;
      blob fur 0.086 (0.39 *. sign) 0.346) [-1.;1.];
    blob 0xde8e78 0.163 0. 0.26;
    blob 0xffbc9c 0.14 (-0.021) 0.225;
    blob 0xffd5ad 0.043 (-0.058) 0.17;
    let eye sign outer inner top bottom iris =
      let x = sign *. 0.39 in
      brush fur 0.056 (x -. 0.135) (-0.22) x (-0.27);
      brush fur 0.056 x (-0.27) (x +. 0.135) (-0.23);
      if detail && dist (face top) (face bottom) < 0.135 *. dist (face inner) (face outer) then
        brush leather 0.026 (x -. 0.11) 0. (x +. 0.11) 0.
      else (
        blob fur 0.132 x 0.;
        let gaze =
          if detail && seen (75+iris) then
            let v = sub (face iris) (mid (face outer) (face inner)) in
            mul (Float.min 1. (0.044 *. r /. Float.max 0.01 (norm v))) v
          else (0.,0.)
        in
        let pupil = add (at x 0.) gaze in
        disk 0x5b3931 (r *. 0.092) pupil;
        disk leather (r *. 0.064) pupil;
        disk 0xffffff (r *. 0.027) (add pupil (mul (-0.03 *. r) down)))
    in
    eye (-1.) 33 133 159 145 468;
    eye 1. 263 362 386 374 473;
    (* Bonnet et pompon dans le repère de la tête. *)
    capsule shadow (0.46 *. r) (at (-0.18) (-0.97)) (at 0.26 (-1.02));
    brush red 0.48 (-0.22) (-0.87) 0.26 (-1.02);
    brush red 0.30 0.20 (-1.16) 0.63 (-1.35);
    brush shadow 0.19 0.55 (-1.32) 0.91 (-1.08);
    brush light 0.13 (-0.28) (-1.20) 0.13 (-1.34);
    blob fur_shadow 0.245 0.93 (-1.02);
    blob fur 0.21 0.90 (-1.06);
    brush ink 0.235 (-0.68) (-0.59) 0.68 (-0.64);
    brush fur_shadow 0.205 (-0.68) (-0.59) 0.68 (-0.64);
    brush fur 0.162 (-0.68) (-0.63) 0.68 (-0.68))
