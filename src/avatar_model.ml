(* Un repère est défini par deux groupes de points MediaPipe. Chaque
   groupe donne un point moyen. L'axe x suit le segment et y lui est
   perpendiculaire. Les distances sont exprimées en longueurs du segment. *)

type stroke = {
  color : string;
  a : float * float;
  b : float * float;
  radius : float;
}
[@@deriving of_yojson]

type face_texture = {
  eyes : (float * float) * (float * float);
  mouth : float * float;
}
[@@deriving of_yojson]

type sprite = {
  file : string;
  a : float * float;
  b : float * float;
  vertical : bool; [@default false]
  mirror : bool; [@default false]
  face : face_texture option; [@default None]
  jaw_travel : float; [@default 0.]
}
[@@deriving of_yojson]

type layer = {
  from : int list;
  toward : int list;
  unless_visible : int list; [@default []]
  strokes : stroke list; [@default []]
  sprite : sprite option; [@default None]
}
[@@deriving of_yojson]

type manifest = { layers : layer list } [@@deriving of_yojson]

type texture = { width : int; height : int; rgba : Ffi.bytes8 }
type model = (layer * (stroke * int) list * (sprite * texture) option) list

let load_png file =
  let width, height =
    In_channel.with_open_bin file (fun input ->
      let header = Bytes.create 24 in
      if In_channel.really_input input header 0 24 <> Some ()
         || Bytes.sub_string header 0 8 <> "\137PNG\r\n\026\n"
      then failwith (file ^ " : PNG attendu");
      (Int32.to_int (Bytes.get_int32_be header 16), Int32.to_int (Bytes.get_int32_be header 20)))
  in
  if width < 1 || height < 1 || width > 2048 || height > 2048
  then failwith (file ^ " : dimensions PNG hors limites");
  let rgba = Ffi.bytes8 (width * height * 4) in
  let input = Unix.open_process_args_in "ffmpeg"
    [|"ffmpeg"; "-v"; "error"; "-nostdin"; "-i"; file; "-frames:v"; "1";
      "-threads"; "1"; "-pix_fmt"; "rgba"; "-f"; "rawvideo"; "pipe:1"|] in
  let bytes = Bytes.create (width * height * 4) in
  let got = Fun.protect
    ~finally:(fun () -> ignore (Unix.close_process_in input))
    (fun () -> In_channel.really_input input bytes 0 (Bytes.length bytes))
  in
  if got <> Some () then failwith (file ^ " : image illisible");
  Bytes.iteri (fun i byte -> rgba.{i} <- Char.code byte) bytes;
  {width; height; rgba}

let load path : model =
  let invalid message = failwith (path ^ " : " ^ message) in
  let config =
    try
      match manifest_of_yojson (Yojson.Safe.from_file path) with
      | Ok m -> m
      | Error field -> invalid ("champ invalide " ^ field)
    with Yojson.Json_error message -> invalid message
  in
  let coordinate x = Float.is_finite x && Float.abs x <= 20. in
  let point (x,y) = coordinate x && coordinate y in
  let anchor i = i >= 0 && i < 553 in
  let textures = Hashtbl.create 8 in
  let compile layer =
    if layer.from = [] || layer.toward = []
       || not (List.for_all anchor (layer.from @ layer.toward @ layer.unless_visible))
    then invalid "repère invalide";
    let stroke (s : stroke) =
      if not (point s.a && point s.b && s.radius > 0. && coordinate s.radius)
      then invalid "trait invalide";
      if String.length s.color <> 6 ||
         not (String.for_all (function '0'..'9' | 'a'..'f' | 'A'..'F' -> true | _ -> false) s.color)
      then invalid "couleur attendue au format RRGGBB";
      (s, int_of_string ("0x" ^ s.color))
    in
    let texture = Option.map (fun sprite ->
      let x,y = sprite.a and u,v = sprite.b in
      if not (point sprite.a && point sprite.b && x < u && y < v
              && sprite.jaw_travel >= 0. && sprite.jaw_travel <= 0.5)
         || Filename.basename sprite.file <> sprite.file
         || not (Filename.check_suffix sprite.file ".png")
      then invalid "image ou rectangle invalide";
      let uv (x,y) = x > 0. && x < 1. && y > 0. && y < 1. in
      Option.iter (fun face ->
        let left,right = face.eyes in
        if not (uv left && uv right && uv face.mouth)
        then invalid "repères du visage hors de l’image") sprite.face;
      let image = match Hashtbl.find_opt textures sprite.file with
        | Some image -> image
        | None ->
            let image = load_png (Filename.concat (Filename.dirname path) sprite.file) in
            Hashtbl.add textures sprite.file image;
            image
      in
      (sprite,image)
    ) layer.sprite in
    (layer, List.map stroke layer.strokes, texture)
  in
  if config.layers = [] then invalid "aucun calque";
  List.map compile config.layers

type t = {
  path : string;
  mutable signature : (string * (float * float * int * int) option) list option;
  mutable model : model;
  mutable next_check : float;
}

let open_dir dir =
  { path = Filename.concat dir "avatar.json"; signature = None; model = []; next_check = 0. }

let refresh t ~warn =
  let now = Unix.gettimeofday () in
  if now >= t.next_check then (
    t.next_check <- now +. 0.5;
    let dir = Filename.dirname t.path in
    let pngs =
      try Sys.readdir dir |> Array.to_list |> List.filter (fun f -> Filename.check_suffix f ".png")
          |> List.sort String.compare |> List.map (Filename.concat dir)
      with Sys_error _ -> []
    in
    let stamp path =
      let info = try
        let info = Unix.stat path in
        Some (info.st_mtime, info.st_ctime, info.st_ino, info.st_size)
      with Unix.Unix_error _ -> None in
      path, info
    in
    let key = Some (List.map stamp (t.path :: pngs)) in
    if t.signature <> key then (
      t.signature <- key;
      try t.model <- load t.path
      with
      | Failure message | Sys_error message -> warn message
      | Unix.Unix_error (error, operation, _) -> warn (operation ^ " : " ^ Unix.error_message error)))

let mouth_opening tracker img =
  let open Skeleton in
  let seen i = visible tracker (75+i) and pt i = point tracker img (75+i) in
  if List.for_all seen [13;14;61;291] then
    let across = sub (pt 291) (pt 61) in
    let down_x, down_y = perp (unit across) in
    let dx,dy = sub (pt 14) (pt 13) in
    clamp 0. 1. ((Float.abs (dx *. down_x +. dy *. down_y) /. Float.max 1. (norm across) -. 0.035) /. 0.45)
  else 0.

(* Déformations locales de la photo, en coordonnées normalisées du PNG.
   Les points MediaPipe pilotent le regard, la fermeture des paupières
   et l'ouverture de la bouche indépendamment de la rotation de la tête. *)
let face_warp tracker img axis controls =
  let open Skeleton in
  let seen i = visible tracker (75+i) and pt i = point tracker img (75+i) in
  let project (x,y) (u,v) = x*.u +. y*.v in
  let horizontal = unit axis in
  let down = perp horizontal in
  let eye (cx,cy) corner inner upper lower iris =
    let width = Float.max 1. (dist (pt corner) (pt inner)) in
    let measured =
      if seen upper && seen lower then Float.abs (project (sub (pt lower) (pt upper)) down) /. width
      else 0.20
    in
    let blink = clamp 0. 1. ((0.115 -. measured) /. 0.085) in
    let aperture = clamp 0. 1. ((measured -. 0.11) /. 0.15) in
    let gx,gy =
      if seen iris then (
        let offset = sub (pt iris) (mid (pt corner) (pt inner)) in
        (clamp (-0.036) 0.036 (0.23 *. project offset horizontal /. width),
         clamp (-0.022) 0.022 (0.18 *. project offset down /. width))
      ) else (0.,0.)
    in
    (cx,cy,blink,aperture,gx,gy)
  in
  let left,right = controls.eyes in
  let eyes = [eye left 33 133 159 145 468; eye right 362 263 386 374 473] in
  let mx,my = controls.mouth in
  let opening = mouth_opening tracker img in
  let center =
    if seen 33 && seen 263 && seen 1 then
      clamp (-0.050) 0.050
        (0.26 *. project (sub (pt 1) (mid (pt 33) (pt 263))) horizontal /. Float.max 1. (dist (pt 33) (pt 263)))
    else 0.
  in
  let spot dx dy rx ry =
    let x = dx /. rx and y = dy /. ry in
    let k = Float.max 0. (1. -. x*.x -. y*.y) in k*.k
  in
  fun x y ->
    if x < 0.23 || x > 0.89 || y < 0.28 || y > 0.78 then x,y,0. else
    let x = x -. center *. spot (x -. 0.56) (y -. 0.49) 0.30 0.29 in
    let dx = x -. mx and dy = y -. my in
    let oral = spot dx dy 0.17 0.10 in
    let sample_y = y -. opening *. oral *. dy *. 0.95 in
    let mouth_dark = opening *. 0.97 *. Float.min 1. (1.7 *. spot dx (dy -. 0.013) 0.138 (0.005 +. 0.051 *. opening)) in
    let apply_eye (sample_x,sample_y,dark as sample) (cx,cy,blink,aperture,gx,gy) =
      let dx = x -. cx and dy = y -. cy in
      if Float.abs dx >= 0.079 || Float.abs dy >= 0.054 then sample
      else
        let pupil = spot dx dy 0.077 0.052 in
        let lid = spot dx dy 0.078 0.040 in
        let horizontal = dx /. 0.067 in
        let crease_y = cy +. 0.003 -. 0.009 *. (1. -. horizontal *. horizontal) in
        let crease = blink *. 0.72 *. spot dx (y -. crease_y) 0.066 0.0045 in
        (sample_x -. gx *. pupil *. (1. -. blink),
         sample_y -. (gy +. aperture *. dy *. 1.1) *. pupil *. (1. -. blink) +. blink *. 0.029 *. lid,
         Float.max dark crease)
    in
    List.fold_left apply_eye (x,sample_y,mouth_dark) eyes

let draw_sprite tracker (img : Img.t) (ox,oy) (dx,dy) (sprite, texture) =
  let warp = Option.map (face_warp tracker img (dx,dy)) sprite.face in
  let x0,y0 = sprite.a and x1,y1 = sprite.b in
  let descent =
    if sprite.jaw_travel = 0. then 0.
    else (y1 -. y0) *. sprite.jaw_travel *. mouth_opening tracker img
  in
  let y0 = y0 +. descent and y1 = y1 +. descent in
  let project x y = ox +. x*.dx -. y*.dy, oy +. x*.dy +. y*.dx in
  let corners = [project x0 y0; project x0 y1; project x1 y0; project x1 y1] in
  let bounds coordinate size =
    let values = List.map coordinate corners in
    let low = List.fold_left Float.min infinity values
    and high = List.fold_left Float.max neg_infinity values in
    (max 0 (int_of_float (floor low)), min (size-1) (int_of_float (ceil high)))
  in
  let left,right = bounds fst img.w and top,bottom = bounds snd img.h in
  let unit = 1. /. (dx*.dx +. dy*.dy) in
  let inv_x = 1. /. (x1 -. x0) and inv_y = 1. /. (y1 -. y0) in
  for y = top to bottom do
    let v = float y +. 0.5 -. oy in
    for x = left to right do
      let u = float x +. 0.5 -. ox in
      let a = ((u*.dx +. v*.dy)*.unit -. x0)*.inv_x
      and b = ((v*.dx -. u*.dy)*.unit -. y0)*.inv_y in
      if a >= 0. && a < 1. && b >= 0. && b < 1. then (
        let tx,ty = if sprite.vertical then 1. -. b,a else a,b in
        let tx = if sprite.mirror then 1. -. tx else tx in
        let tx,ty,shade = match warp with None -> tx,ty,0. | Some warp -> warp tx ty in
        let index size pos = max 0 (min (size-1) (int_of_float (pos *. float size))) in
        let tx = index texture.width tx and ty = index texture.height ty in
        let src = 4*(ty*texture.width+tx) in
        let alpha = texture.rgba.{src+3} in
        if alpha > 0 then (
          let dst = 3*(y*img.w+x) in
          for channel = 0 to 2 do
            let old = Img.get img.d (dst+channel) in
            let original = texture.rgba.{src+channel} in
            let color =
              if shade = 0. then original
              else int_of_float (float original *. (1. -. shade) +. (if channel = 0 then 45. else 23.) *. shade)
            in
            Img.set img.d (dst+channel) ((color*alpha + old*(255-alpha) + 127) / 255)
          done)
      )
    done
  done

let draw t tracker img =
  let open Skeleton in
  let seen = visible tracker and pos = point tracker img in
  let average points =
    mul (1. /. float (List.length points))
      (List.fold_left (fun sum i -> add sum (pos i)) (0.,0.) points)
  in
  List.iter (fun (layer, strokes, texture) ->
    if List.for_all seen layer.from && List.for_all seen layer.toward
       && (layer.unless_visible = [] || not (List.for_all seen layer.unless_visible))
    then (
      let origin = average layer.from in
      let axis = sub (average layer.toward) origin in
      let length = norm axis in
      if length >= 2. then (
        let cross = perp axis in
        let at (x,y) = add origin (add (mul x axis) (mul y cross)) in
        Option.iter (draw_sprite tracker img origin axis) texture;
        List.iter (fun ((s : stroke), color) ->
          stroke img color (s.radius *. length) (at s.a) (at s.b)) strokes)
    )) t.model
