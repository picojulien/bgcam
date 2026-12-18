(* bgcam : lit une webcam, détoure la personne, floute ou remplace le fond,
   et publie le résultat sur une webcam virtuelle (v4l2loopback). Les gestes
   de la main changent le fond. *)

let now = Unix.gettimeofday

(* Messages horodatés (heure locale, à la milliseconde) : on peut relier un
   geste détecté au moment où il a été fait. *)
let log fmt =
  Printf.ksprintf
    (fun s ->
      let t = now () in
      let tm = Unix.localtime t in
      Printf.eprintf "bgcam %02d:%02d:%02d.%03d: %s\n%!" tm.tm_hour tm.tm_min tm.tm_sec
        (int_of_float ((t -. Float.of_int (truncate t)) *. 1000.))
        s)
    fmt

(* ------------------------------------------------------------------------
   Fonds *)

(* Fond animé préchargé, joué en boucle selon la durée de chaque trame. *)
type loop = { frames : Img.t array; ends : float array (* secondes *) }

let max_loop_frames = 600

let load_loop path w h =
  match String.lowercase_ascii (Filename.extension path) with
  | ".jpg" | ".jpeg" ->
      { frames = [| Img.cover (Img.load_jpeg path) w h |]; ends = [| 1. |] }
  | ".webp" ->
      let dec, sw, sh = Ffi.Webp.open_ (Img.read_file path) in
      let raw = Img.create sw sh in
      let rec read acc n =
        (* Toujours lire jusqu'au bout : c'est ce qui libère le décodeur. *)
        let ts = Ffi.Webp.next dec raw.d in
        if ts < 0 then List.rev acc
        else if n >= max_loop_frames then read acc n
        else read ((Img.cover raw w h, float ts /. 1000.) :: acc) (n + 1)
      in
      let frames = read [] 0 in
      if frames = [] then failwith (path ^ " : aucune trame");
      {
        frames = Array.of_list (List.map fst frames);
        ends = Array.of_list (List.map (fun (_, t) -> Float.max t 0.001) frames);
      }
  | _ -> failwith (path ^ " : format non pris en charge (WebP ou JPEG)")

(* Vidéo (WebM, MP4…) décodée en continu par ffmpeg, en boucle, au rythme
   de la vidéo. Un domaine lit les trames ; la boucle principale prend la
   plus récente. ffmpeg ne tourne que tant que le fond est affiché. *)
type video = {
  pid : int; (* 0 : image fixe, pas de processus *)
  vm : Mutex.t;
  mutable front : Img.t; (* dernière trame complète *)
  primed : bool Atomic.t; (* [front] contient une trame *)
  ended : bool Atomic.t; (* fin du fichier (lecture sans boucle) *)
}

let video_exts = [ ".webm"; ".mp4"; ".mkv"; ".mov"; ".gif"; ".avi" ]

(* [loop] : relit le fichier sans fin. [ss], [dur] : ne joue que ce segment
   (secondes ; pas de boucle conseillée). [init] : image affichée tant que
   la première trame n'est pas décodée. *)
let start_video ?(loop = true) ?(ss = 0.) ?dur ?init path w h =
  let rd, wr = Unix.pipe ~cloexec:true () in
  let filter =
    Printf.sprintf "scale=%d:%d:force_original_aspect_ratio=increase,crop=%d:%d" w h w h
  in
  let args =
    Array.of_list
      ([ "ffmpeg"; "-hide_banner"; "-loglevel"; "error"; "-nostdin"; "-re" ]
      @ (if loop then [ "-stream_loop"; "-1" ] else [])
      @ (if ss > 0. then [ "-ss"; Printf.sprintf "%.3f" ss ] else [])
      @ (match dur with Some d -> [ "-t"; Printf.sprintf "%.3f" d ] | None -> [])
      @ [ "-i"; path; "-vf"; filter; "-pix_fmt"; "rgb24"; "-f"; "rawvideo"; "pipe:1" ])
  in
  let pid =
    try Unix.create_process "ffmpeg" args Unix.stdin wr Unix.stderr
    with Unix.Unix_error _ -> failwith "ffmpeg introuvable (nécessaire pour les vidéos)"
  in
  Unix.close wr;
  let v =
    {
      pid;
      vm = Mutex.create ();
      front = (match init with Some i -> Img.copy i | None -> Img.create w h);
      primed = Atomic.make (init <> None);
      ended = Atomic.make false;
    }
  in
  let back = ref (Img.create w h) in
  let size = w * h * 3 in
  let rec fill off =
    off = size
    || (let n = Unix.read_bigarray rd !back.d off (size - off) in
        n > 0 && fill (off + n))
  in
  ignore
    (Domain.spawn (fun () ->
         (try
            while fill 0 do
              Mutex.lock v.vm;
              let f = v.front in
              v.front <- !back;
              back := f;
              Mutex.unlock v.vm;
              Atomic.set v.primed true
            done
          with Unix.Unix_error _ -> ());
         Unix.close rd;
         ignore (Unix.waitpid [] pid);
         Atomic.set v.ended true));
  v

(* SIGKILL : ffmpeg ne tente pas de finir d'écrire dans un tuyau fermé. *)
let stop_video v =
  if v.pid > 0 then try Unix.kill v.pid Sys.sigkill with Unix.Unix_error _ -> ()

let image_exts = [ ".png"; ".jpg"; ".jpeg"; ".webp" ]

let is_image path = List.mem (String.lowercase_ascii (Filename.extension path)) image_exts

(* Image fixe décodée une fois par ffmpeg (PNG sans perte), à la taille du
   fond, présentée comme une vidéo toujours prête. *)
let load_still path w h =
  let rd, wr = Unix.pipe ~cloexec:true () in
  let filter =
    Printf.sprintf "scale=%d:%d:force_original_aspect_ratio=increase,crop=%d:%d" w h w h
  in
  let pid =
    try
      Unix.create_process "ffmpeg"
        [| "ffmpeg"; "-hide_banner"; "-loglevel"; "error"; "-nostdin"; "-i"; path; "-vf";
           filter; "-frames:v"; "1"; "-pix_fmt"; "rgb24"; "-f"; "rawvideo"; "pipe:1" |]
        Unix.stdin wr Unix.stderr
    with Unix.Unix_error _ -> failwith "ffmpeg introuvable (nécessaire pour les images)"
  in
  Unix.close wr;
  let img = Img.create w h in
  let size = w * h * 3 in
  let rec fill off =
    off = size
    ||
    let n = Unix.read_bigarray rd img.d off (size - off) in
    n > 0 && fill (off + n)
  in
  let ok = fill 0 in
  Unix.close rd;
  ignore (Unix.waitpid [] pid);
  if not ok then failwith (path ^ " : image illisible");
  { pid = 0; vm = Mutex.create (); front = img; primed = Atomic.make true; ended = Atomic.make false }

(* Copie de la trame courante. *)
let snapshot v = Mutex.protect v.vm (fun () -> Img.copy v.front)

(* Scène : un dossier décrit par scene.json (voir Scene_conf). Les états
   sont joués en boucle (image fixe ou clip), dans l'ordre du fichier ; une
   transition est une suite d'étapes jouées une fois, puis on arrive à
   l'état suivant. Redemander la scène passe à l'état suivant.

   Sans scene.json : les clips sans tiret sont des états (ordre
   alphabétique) et "a-b" est la transition de a vers b. *)
type step = { path : string; start : float; stop : float option }

type scene = {
  conf : Scene_conf.t;
  stills : (string * video) list; (* images fixes déjà décodées, par chemin *)
  states : (string * string) array; (* nom, chemin *)
  trans : (string * string * step list) list; (* de, vers, étapes *)
  first : int; (* état de départ *)
  mutable state : int;
  mutable target : int option; (* transition en cours vers cet état *)
  mutable queue : step list; (* étapes restantes de la transition *)
  mutable step_end : float; (* fin de l'étape image en cours *)
  mutable player : video option;
  mutable fade_from : Img.t option; (* fondu depuis cette image… *)
  mutable fade_t0 : float; (* …commencé à cet instant *)
  on_absent : int option; (* état à rejoindre à la sortie du champ *)
  on_present : int option; (* … et au retour *)
  mutable pending : int option; (* état demandé, en attente de la fin d'une transition *)
  keep : Ffi.bytes8 option;
      (* masque.jpg : zones non tamisées en l'absence de personne *)
}

let fade_time = 0.6

(* Description par défaut, d'après les noms de fichiers du dossier. *)
let conf_of_names dir =
  let files =
    Sys.readdir dir |> Array.to_list
    |> List.filter (fun f ->
           let e = String.lowercase_ascii (Filename.extension f) in
           List.mem e video_exts || List.mem e image_exts)
    |> List.sort compare
  in
  (* Une image et une vidéo de même nom : l'image l'emporte. *)
  let files =
    List.filter
      (fun f ->
        is_image f
        || not
             (List.exists
                (fun g -> is_image g && Filename.remove_extension g = Filename.remove_extension f)
                files))
      files
  in
  let named = List.map (fun f -> (Filename.remove_extension f, f)) files in
  let states =
    List.filter_map
      (fun (n, f) -> if String.contains n '-' then None else Some { Scene_conf.State.name = n; file = f })
      named
  in
  let transitions =
    List.filter_map
      (fun (n, f) ->
        match String.index_opt n '-' with
        | None -> None
        | Some i ->
            Some
              {
                Scene_conf.Transition.from = String.sub n 0 i;
                to_ = String.sub n (i + 1) (String.length n - i - 1);
                steps = [ { Scene_conf.Step.file = f; start = 0.; stop = None } ];
              })
      named
  in
  { Scene_conf.start = None; gesture = None; gesture_options = Scene_conf.Gesture.default;
    teleport_delay = None; teleport_time = None;
    states; transitions; on_absent = None; on_present = None }

let scene_config dir =
  let path = Filename.concat dir "scene.json" in
  if Sys.file_exists path then Scene_conf.load path else conf_of_names dir

let load_scene dir (conf : Scene_conf.t) w h =
  let keep =
    let path = Filename.concat dir "masque.jpg" in
    if not (Sys.file_exists path) then None
    else
      let m = Img.cover (Img.load_jpeg path) w h in
      let k = Ffi.bytes8 (w * h) in
      for p = 0 to (w * h) - 1 do
        Img.set k p (Img.get m.d (p * 3))
      done;
      Some k
  in
  let at f = Filename.concat dir f in
  if conf.states = [] then failwith (dir ^ " : aucun état");
  let states = Array.of_list (List.map (fun (s : Scene_conf.State.t) -> (s.name, at s.file)) conf.states) in
  let index name =
    let rec go i =
      if i >= Array.length states then failwith (dir ^ " : état inconnu : " ^ name)
      else if fst states.(i) = name then i
      else go (i + 1)
    in
    go 0
  in
  let trans =
    List.map
      (fun (t : Scene_conf.Transition.t) ->
        ignore (index t.from, index t.to_);
        ( t.from,
          t.to_,
          List.map
            (fun (s : Scene_conf.Step.t) -> { path = at s.file; start = s.start; stop = s.stop })
            t.steps ))
      conf.transitions
  in
  let images =
    List.sort_uniq compare
      (List.filter is_image
         (List.map snd (Array.to_list states)
         @ List.concat_map (fun (_, _, steps) -> List.map (fun s -> s.path) steps) trans))
  in
  {
    conf;
    stills = List.map (fun p -> (p, load_still p w h)) images;
    states;
    trans;
    first = (match conf.start with Some n -> index n | None -> 0);
    state = 0;
    target = None;
    queue = [];
    step_end = 0.;
    player = None;
    fade_from = None;
    fade_t0 = 0.;
    on_absent = Option.map index conf.on_absent;
    on_present = Option.map index conf.on_present;
    pending = None;
    keep;
  }

let begin_play sc ?init ~fade player =
  sc.player <- Some player;
  sc.fade_from <- (if fade then init else None);
  sc.fade_t0 <- now ()

(* Joue en boucle l'état courant. *)
let scene_play_state sc ?init ?(fade = false) w h =
  Option.iter stop_video sc.player;
  let path = snd sc.states.(sc.state) in
  begin_play sc ?init ~fade
    (match List.assoc_opt path sc.stills with
    | Some v -> v
    | None -> start_video ?init path w h)

(* Joue une étape de transition, une seule fois. *)
let scene_play_step sc ?init ?(fade = false) st w h =
  Option.iter stop_video sc.player;
  let dur = Option.map (fun e -> e -. st.start) st.stop in
  begin_play sc ?init ~fade
    (match List.assoc_opt st.path sc.stills with
    | Some v ->
        sc.step_end <- now () +. Option.value dur ~default:1.;
        v
    | None -> start_video ~loop:false ~ss:st.start ?dur ?init st.path w h)

let scene_stop sc =
  Option.iter stop_video sc.player;
  sc.player <- None;
  sc.target <- None;
  sc.queue <- []

let scene_enter sc w h =
  sc.pending <- None;
  sc.state <- sc.first;
  sc.target <- None;
  sc.queue <- [];
  scene_play_state sc w h

(* Rejoint l'état [next] par sa transition (un fondu s'il n'y en a pas) ;
   sans effet pendant une transition ou si la scène y est déjà. *)
let scene_goto sc w h next =
  if sc.target = None && next <> sc.state then begin
    let init = Option.map snapshot sc.player in
    let a = fst sc.states.(sc.state) and b = fst sc.states.(next) in
    log "scène : %s -> %s" a b;
    match List.find_opt (fun (f, t, _) -> f = a && t = b) sc.trans with
    | Some (_, _, st :: rest) ->
        sc.target <- Some next;
        sc.queue <- rest;
        scene_play_step sc ?init ~fade:true st w h
    | _ ->
        sc.state <- next;
        scene_play_state sc ?init ~fade:true w h
  end

(* Passe à l'état suivant ; sans effet pendant une transition. *)
let scene_advance sc w h = scene_goto sc w h ((sc.state + 1) mod Array.length sc.states)

(* Absence ou retour : l'état voulu est rejoint tout de suite, ou à la fin
   de la transition en cours. *)
let scene_want sc w h state =
  sc.pending <- Some state;
  scene_goto sc w h state

(* À chaque trame : une étape terminée laisse place à la suivante, la
   dernière à la boucle de l'état atteint, en reprenant la dernière image. *)
let scene_tick sc w h =
  match (sc.target, sc.player) with
  | Some next, Some v ->
      let over = if v.pid = 0 then now () >= sc.step_end else Atomic.get v.ended in
      if over then begin
        let init = snapshot v in
        (* Les images se fondent entre elles ; les segments de film se
           raccordent par une coupe. *)
        let fade_next path = v.pid = 0 || is_image path in
        match sc.queue with
        | st :: rest ->
            sc.queue <- rest;
            scene_play_step sc ~init ~fade:(fade_next st.path) st w h
        | [] ->
            sc.state <- next;
            sc.target <- None;
            scene_play_state sc ~init ~fade:(v.pid = 0 || is_image (snd sc.states.(next))) w h
      end
  | None, Some _ -> (
      match sc.pending with
      | Some s when s <> sc.state -> scene_goto sc w h s
      | _ -> sc.pending <- None)
  | _ -> ()

type source = Loop of loop | Video of string * video option ref | Scene of scene

let loop_frame l t =
  let n = Array.length l.frames in
  let t = Float.rem t l.ends.(n - 1) in
  let rec find i = if i >= n - 1 || t < l.ends.(i) then i else find (i + 1) in
  l.frames.(find 0)

type backgrounds = {
  cfg : Config.t;
  order : string list; (* blur, fonds configurés, none *)
  loops : (string, source) Hashtbl.t;
  mutable current : string;
  mutable since : float;
  mutable selected : string option; (* conservée pendant le flou et la vue brute *)
  scene_gesture : Scene_conf.binding Atomic.t;
  mutable reload_error : string option;
}

(* Relire la description avant de quitter le fond actif. Si elle n'a pas
   changé, conserver les images décodées. *)
let prepare b name =
  match List.assoc_opt name b.cfg.backgrounds with
  | Some path when Sys.file_exists path && Sys.is_directory path ->
      let conf = scene_config path in
      (match Hashtbl.find_opt b.loops name with
      | Some (Scene sc) when sc.conf = conf -> ()
      | _ ->
          let sc = load_scene path conf b.cfg.width b.cfg.height in
          Hashtbl.replace b.loops name (Scene sc));
      b.selected <- Some name;
      b.reload_error <- None;
      Atomic.set b.scene_gesture (Scene_conf.binding name conf);
      log "scène %s : geste %s" name (Option.value conf.gesture ~default:"(aucun)")
  | Some path when not (Hashtbl.mem b.loops name) ->
      let ext = String.lowercase_ascii (Filename.extension path) in
      if not (Sys.file_exists path) then failwith (path ^ " : fichier absent");
      Hashtbl.replace b.loops name
        (if List.mem ext video_exts then Video (path, ref None)
         else Loop (load_loop path b.cfg.width b.cfg.height))
  | _ -> ()

let rec apply b action =
  match action with
  | "next" | "prev" ->
      let n = List.length b.order in
      let i = Option.get (List.find_index (( = ) b.current) b.order) in
      let j = if action = "next" then i + 1 else i + n - 1 in
      apply b (List.nth b.order (j mod n))
  | name when not (List.mem name b.order) -> log "fond inconnu : %S" name
  | name when name = b.current -> (
      match Hashtbl.find_opt b.loops name with
      | Some (Scene sc) -> scene_advance sc b.cfg.width b.cfg.height
      | _ -> ())
  | name -> (
      match prepare b name with
      | exception (Failure msg | Sys_error msg) -> log "fond %s inchangé : %s" b.current msg
      | () ->
        log "fond -> %s" name;
        b.since <- now ();
        (* La vidéo quittée s'arrête, celle choisie repart du début. *)
        (match Hashtbl.find_opt b.loops b.current with
        | Some (Video (_, r)) ->
            Option.iter stop_video !r;
            r := None
        | Some (Scene sc) -> scene_stop sc
        | _ -> ());
        (match Hashtbl.find_opt b.loops name with
        | Some (Video _ | Loop _) ->
            b.selected <- None;
            Atomic.set b.scene_gesture None
        | _ -> ());
        b.current <- name;
        match Hashtbl.find_opt b.loops name with
        | Some (Video (path, r)) when !r = None ->
            r := Some (start_video path b.cfg.width b.cfg.height)
        | Some (Scene sc) -> scene_enter sc b.cfg.width b.cfg.height
        | _ -> ())

(* Repos (aucun lecteur sur la webcam virtuelle) : les processus ffmpeg des
   fonds s'arrêtent ; à la reprise, le fond courant repart (une scène dans son
   état courant, une vidéo du début). *)
let pause_backgrounds b =
  Hashtbl.iter
    (fun _ -> function
      | Video (_, r) ->
          Option.iter stop_video !r;
          r := None
      | Scene sc -> scene_stop sc
      | Loop _ -> ())
    b.loops

let resume_backgrounds b w h =
  match Hashtbl.find_opt b.loops b.current with
  | Some (Video (path, r)) when !r = None -> r := Some (start_video path w h)
  | Some (Scene sc) -> scene_play_state sc w h
  | _ -> ()

(* Relire uniquement la scène choisie. Un réglage de geste ou de retour peut être
   appliqué pendant un clip. Une nouvelle chronologie attend sa fin. *)
let refresh_scene b name dir sc =
  let path = Filename.concat dir "scene.json" in
  if Sys.file_exists path then (
    let conf = Scene_conf.load path in
    if conf <> sc.conf then (
      let settings_only =
        { sc.conf with
          gesture = conf.gesture; gesture_options = conf.gesture_options;
          teleport_delay = conf.teleport_delay; teleport_time = conf.teleport_time } = conf
      in
      if settings_only || sc.target = None then (
        let next =
          if settings_only then { sc with conf }
          else (
            let w = b.cfg.width and h = b.cfg.height in
            let next = load_scene dir conf w h in
            let old_name, old_path = sc.states.(sc.state) in
            next.state <- Option.value ~default:next.first
              (Array.find_index (fun (n, _) -> n = old_name) next.states);
            if snd next.states.(next.state) = old_path then next.player <- sc.player
            else if sc.player <> None then (
              scene_play_state next w h;
              scene_stop sc);
            next)
        in
        Hashtbl.replace b.loops name (Scene next);
        Atomic.set b.scene_gesture (Scene_conf.binding name conf);
        log "scène %s : configuration rechargée" name)))

let refresh_selected b =
  Option.iter
    (fun name ->
      match Hashtbl.find_opt b.loops name, List.assoc_opt name b.cfg.backgrounds with
      | Some (Scene sc), Some dir ->
          (try
             refresh_scene b name dir sc;
             b.reload_error <- None
           with Failure msg | Sys_error msg ->
             if b.reload_error <> Some msg then log "scène %s inchangée : %s" name msg;
             b.reload_error <- Some msg)
      | _ -> ())
    b.selected

let teleport_settings b =
  let cfg = b.cfg in
  match Hashtbl.find_opt b.loops b.current with
  | Some (Scene sc) ->
      (Option.value sc.conf.teleport_delay ~default:cfg.teleport_delay,
       Option.value sc.conf.teleport_time ~default:cfg.teleport_time)
  | _ -> (cfg.teleport_delay, cfg.teleport_time)

(* Une désactivation à chaud annule aussi une matérialisation en cours. *)
let teleport_phase ~delay ~duration ~away ~start t =
  if delay < 0. then (start := infinity; None)
  else if away then Some (-1.)
  else if !start = infinity then None
  else
    let p = (t -. !start -. delay) /. Float.max 0.1 duration in
    if p >= 1. then (start := infinity; None) else Some p

(* Résoudre sur le domaine principal, où la dernière variante est connue. *)
let gesture_apply b (live : Live.t) key =
  let action = Scene_conf.resolve ~global:b.cfg.gesture_map ~local:(Atomic.get b.scene_gesture) key in
  let desc = Printf.sprintf "%s -> %s" key (Option.fold ~none:"(non associé)" ~some:fst action) in
  log "geste %s" desc;
  live.fired <- desc;
  match action with
  | Some (name, options) when name <> b.current || options.advance -> apply b name
  | _ -> ()

let backgrounds (cfg : Config.t) =
  let order = ("blur" :: List.map fst cfg.backgrounds) @ [ "none" ] in
  let b =
    { cfg; order; loops = Hashtbl.create 8; current = "blur"; since = now ();
      selected = None; scene_gesture = Atomic.make None; reload_error = None }
  in
  apply b cfg.default_bg;
  b

(* ------------------------------------------------------------------------
   Gestes : reconnus dans un domaine séparé, sur la trame la plus récente,
   pour ne pas ralentir la boucle vidéo. *)

type watcher = {
  m : Mutex.t;
  ready : Condition.t;
  shared : Img.t;
  mutable fresh : bool;
  mutable idle : bool;
  gesture : string option Atomic.t;
  finished : bool Atomic.t; (* fin de l'enregistrement *)
}

let debug_gestures = ref false

(* Saut de segmentation : si l'image a peu bougé depuis la dernière trame
   segmentée, on réutilise le masque (la composition, elle, utilise la trame
   fraîche). [skip_thr] = seuil sur le mouvement (0 : désactivé). *)
let skip_thr = ref 0.
let debug_motion = ref false
let max_reuse = 1.0 (* secondes : resegmentation forcée *)

(* Mouvement entre [frame] et la grille [ref_] (64x36 échantillons de vert) :
   plus forte différence moyenne par cellule de 4x4 échantillons (16x9). Si
   [store], [ref_] est remplacée par la trame courante. *)
let motion ?(cur = Array.make (64 * 36) 0) (frame : Img.t) ref_ ~store =
  for j = 0 to 35 do
    let y = ((2 * j) + 1) * frame.h / 72 in
    for i = 0 to 63 do
      let x = ((2 * i) + 1) * frame.w / 128 in
      cur.((j * 64) + i) <- Bigarray.Array1.unsafe_get frame.d ((((y * frame.w) + x) * 3) + 1)
    done
  done;
  let worst = ref 0 in
  for cj = 0 to 8 do
    for ci = 0 to 15 do
      let sum = ref 0 in
      for j = 0 to 3 do
        for i = 0 to 3 do
          let k = (((cj * 4) + j) * 64) + (ci * 4) + i in
          sum := !sum + abs (cur.(k) - ref_.(k))
        done
      done;
      if !sum > !worst then worst := !sum
    done
  done;
  if store then Array.blit cur 0 ref_ 0 (64 * 36);
  float !worst /. 16.

(* Enregistrement d'un geste : [samples] plongements, pris après un délai
   pour laisser le temps de se mettre en place. *)
type record = { name : string; samples : int }

let record_delay = 3.

(* Attend une trame fraîche et la copie dans [local]. *)
let take w local =
  Mutex.lock w.m;
  w.idle <- true;
  while not w.fresh do
    Condition.wait w.ready w.m
  done;
  Bigarray.Array1.blit w.shared.d local.Img.d;
  w.fresh <- false;
  w.idle <- false;
  Mutex.unlock w.m

let record_gesture hands w (r : record) =
  let local = Img.create w.shared.w w.shared.h in
  let start = now () in
  log "enregistrement de %S dans %.0f s : prendre la pose, puis la varier un \
       peu (inclinaison, distance, main gauche ou droite)" r.name record_delay;
  let acc = ref [] and n = ref 0 in
  while !n < r.samples do
    take w local;
    let began = now () in
    if began -. start >= record_delay && Hands.embed hands local then (
      acc := Hands.embedding hands :: !acc;
      incr n;
      if !n mod 10 = 0 then log "%d / %d" !n r.samples);
    Unix.sleepf (Float.max 0. (0.05 -. (now () -. began)))
  done;
  let path = Custom.save r.name (List.rev !acc) in
  log "%d exemples ajoutés à %s" r.samples path;
  Atomic.set w.finished true

(* Un geste déclenche une fois, après avoir été tenu [hold] secondes, puis
   plus rien pendant [cooldown] secondes. Les gestes personnels passent
   avant les gestes prédéfinis quand ils sont assez proches. *)
(* Durée d'absence d'un geste avant qu'il puisse redéclencher. *)
let release = 0.8

(* Une brève perte de détection conserve le début du geste, mais seule
   une nouvelle observation positive peut le déclencher. *)
let held candidate now seen (options : Scene_conf.Gesture.t) default_hold =
  match seen, !candidate with
  | None, Some (_, _, last, grace) when now -. last <= grace -> false
  | None, _ -> candidate := None; false
  | Some key, prev ->
      let since =
        match prev with
        | Some (old, start, _, _) when old = key -> start
        | _ -> now
      in
      candidate := Some (key, since, now, options.grace);
      now -. since >= Option.value options.hold ~default:default_hold

let watch_gestures resolve (live : Live.t) hands w =
  let custom = Custom.load ~classify:(fun v -> fst (Hands.classify_vec hands v)) in
  if not (Custom.is_empty custom) then
    log "gestes personnels : %s"
      (String.concat ", "
         (List.map
            (fun g -> Printf.sprintf "%s (vu comme %s)" g (Custom.usual custom g))
            (Custom.gestures custom)));
  let local = Img.create w.shared.w w.shared.h in
  let candidate = ref None in
  let quiet_until = ref 0. and last_seen = ref "" in
  (* Un geste déclenche une fois, puis doit être absent [release] secondes
     (main perdue, ou autre geste vu à sa place) avant de redéclencher :
     une pose tenue que la reconnaissance fait hésiter entre deux gestes ne
     redéclenche pas. *)
  let last_hit = Hashtbl.create 8 and fired = Hashtbl.create 8 in
  let g_ref = Array.make (64 * 36) 0 and g_cur = Array.make (64 * 36) 0 in
  let g_t = ref 0. and g_desc = ref "" in
  while true do
    take w local;
    (* Sans main vue et sans mouvement depuis la dernière analyse : on ne
       relance pas le détecteur de paume (resynchro forcée chaque seconde). *)
    let idle =
      !skip_thr > 0. && !candidate = None && !g_desc = "pas de main"
      && now () -. !g_t < max_reuse
      && motion ~cur:g_cur local g_ref ~store:false < !skip_thr
    in
    if idle then Unix.sleepf 0.1
    else begin
    ignore (motion ~cur:g_cur local g_ref ~store:true);
    g_t := now ();
    let began = now () in
    let seen, desc =
      if not (Hands.embed hands local) then (None, "pas de main")
      else
        let mine = Custom.nearest custom (Hands.embedding hands) in
        let name, score = Hands.classify hands in
        let desc =
          Printf.sprintf "%s %.1f%s" name score
            (match mine with
            | Some (n, v, d) -> Printf.sprintf " | perso %s %.0f%% d=%.2f" n (v *. 100.) d
            | None -> "")
        in
        (* Un geste prédéfini reconnu avec assurance l'emporte sur un geste
           personnel dont les exemples ressemblent à autre chose. *)
        let options = Option.fold ~none:Scene_conf.Gesture.default ~some:snd (resolve name) in
        let canned = name <> "None" && score >= Option.value options.min_score ~default:live.min_score in
        match mine with
        | Some (n, v, d)
          when d <= live.max_distance && v > 0.5
               && not (canned && name <> Custom.usual custom n) ->
            (Some n, desc)
        | _ when canned -> (Some name, desc)
        | _ -> (None, desc)
    in
    live.seen <- desc;
    g_desc := desc;
    if !debug_gestures && desc <> !last_seen then (
      log "vu : %s" desc;
      last_seen := desc);
    let t = now () in
    (* Réarme les gestes absents depuis [release] secondes. *)
    Hashtbl.filter_map_inplace
      (fun name () ->
        match Hashtbl.find_opt last_hit name with
        | Some last when t -. last < release -> Some ()
        | _ -> None)
      fired;
    Option.iter (fun name -> Hashtbl.replace last_hit name t) seen;
    let binding = Option.bind seen resolve in
    let options = Option.fold ~none:Scene_conf.Gesture.default ~some:snd binding in
    let ready = held candidate t seen options live.hold in
    (match seen with
     | Some name when ready && binding <> None && t >= !quiet_until
                     && not (Hashtbl.mem fired name) ->
         Hashtbl.replace fired name ();
         quiet_until := t +. live.cooldown;
         Atomic.set w.gesture (Some name)
     | _ -> ());
    (* Dix analyses par seconde quand une main est visible, cinq sinon :
       le détecteur de paume est le modèle le plus coûteux, et la main est
       absente la plupart du temps. *)
    let period = if desc = "pas de main" && !candidate = None then 0.2 else 0.1 in
    Unix.sleepf (Float.max 0. (period -. (now () -. began)))
    end
  done

let watch resolve live record w =
  let hands = Hands.create () in
  match record with
  | Some r -> record_gesture hands w r
  | None -> watch_gestures resolve live hands w

let start_watcher resolve live record w h =
  let w =
    {
      m = Mutex.create ();
      ready = Condition.create ();
      shared = Img.create w h;
      fresh = false;
      idle = false;
      gesture = Atomic.make None;
      finished = Atomic.make false;
    }
  in
  ignore (Domain.spawn (fun () -> watch resolve live record w));
  w

(* Donne la trame au domaine des gestes s'il attend, sans jamais bloquer. *)
let offer w (frame : Img.t) =
  if Mutex.try_lock w.m then (
    if w.idle && not w.fresh then (
      Bigarray.Array1.blit frame.d w.shared.d;
      w.fresh <- true;
      Condition.signal w.ready);
    Mutex.unlock w.m)

(* ------------------------------------------------------------------------
   Boucle principale *)

(* Fichier où bgcam-watch retrouve le processus à signaler. *)
let pidfile () =
  Option.map (fun d -> Filename.concat d "bgcam.pid") (Sys.getenv_opt "XDG_RUNTIME_DIR")

let run ~avatar_override ~config ~bg ~camera ~flip ~no_output ~input ~snapshot ~max_frames ~record ~ui =
  let cfg = Config.load config in
  let cfg = match camera with Some d -> { cfg with cam_device = d } | None -> cfg in
  let cfg = match flip with Some f -> { cfg with flip = f } | None -> cfg in
  if not (List.mem cfg.flip [ "none"; "horizontal"; "h"; "vertical"; "v"; "both"; "hv" ]) then
    failwith (Printf.sprintf "flip = %S : none, horizontal, vertical ou both" cfg.flip);
  (* Repos : fermer et rouvrir la webcam (seulement quand c'est elle la source). *)
  let idle_ctl = ref None and video_input = ref None in
  (* Source : webcam, ou image fixe pour les essais. *)
  let next_frame, (frame : Img.t) =
    match input with
    | Some path when List.mem (String.lowercase_ascii (Filename.extension path)) video_exts ->
        (* Vidéo lue en boucle par ffmpeg, à la place de la webcam. *)
        if not (Sys.file_exists path) then failwith (path ^ " : fichier absent");
        let v = start_video path cfg.width cfg.height in
        video_input := Some v;
        while not (Atomic.get v.primed || Atomic.get v.ended) do
          Unix.sleepf 0.01
        done;
        if not (Atomic.get v.primed) then failwith (path ^ " : vidéo illisible");
        let img = Img.create cfg.width cfg.height in
        (* Cadence de la config, temps de traitement compris. *)
        let due = ref (Unix.gettimeofday ()) in
        let next () =
          due := Float.max (Unix.gettimeofday ()) (!due +. (1. /. float cfg.fps));
          Unix.sleepf (Float.max 0. (!due -. Unix.gettimeofday ()));
          Mutex.protect v.vm (fun () -> Bigarray.Array1.blit v.front.d img.d);
          not (Atomic.get v.ended)
        in
        ignore (next ());
        (next, img)
    | Some path ->
        let img = Img.cover (Img.load_jpeg path) cfg.width cfg.height in
        ((fun () -> Unix.sleepf (1. /. float cfg.fps); true), img)
    | None ->
        let cam, w, h = Ffi.Cam.open_ cfg.cam_device cfg.width cfg.height cfg.fps in
        if (w, h) <> (cfg.width, cfg.height) then
          log "la webcam impose %dx%d au lieu de %dx%d" w h cfg.width cfg.height;
        let img = Img.create w h in
        let cam = ref (Some cam) in
        idle_ctl :=
          Some
            ( (fun () ->
                Option.iter Ffi.Cam.close !cam;
                cam := None),
              fun () ->
                match Ffi.Cam.open_ cfg.cam_device cfg.width cfg.height cfg.fps with
                | c, _, _ ->
                    cam := Some c;
                    true
                | exception Failure msg ->
                    log "webcam indisponible : %s" msg;
                    false );
        ((fun () -> match !cam with Some c -> Ffi.Cam.read c img.d | None -> false), img)
  in
  let cfg = { cfg with width = frame.w; height = frame.h } in
  let w = cfg.width and h = cfg.height in

  (* --bg accepte aussi un chemin (image, vidéo, dossier de scène) : il est
     ajouté aux fonds sous son nom de fichier, gestes next/prev compris. *)
  let cfg, bg =
    match bg with
    | Some p when (not (List.mem_assoc p cfg.backgrounds)) && Sys.file_exists p ->
        let base = Filename.remove_extension (Filename.basename p) in
        let name = if List.mem_assoc base cfg.backgrounds then p else base in
        ({ cfg with backgrounds = cfg.backgrounds @ [ (name, p) ] }, Some name)
    | _ -> (cfg, bg)
  in
  let bgs = backgrounds cfg in
  Option.iter (apply bgs) bg;
  let live = Live.of_config cfg in
  Option.iter (fun avatar -> live.avatar <- avatar) avatar_override;
  let avatar_models = Hashtbl.create 4 in
  let model name =
    match Hashtbl.find_opt avatar_models name with
    | Some model -> model
    | None ->
        let dir = Option.value (List.assoc_opt name cfg.avatars) ~default:(Config.expand_home name) in
        let model = Avatar_model.open_dir dir in
        Hashtbl.add avatar_models name model;
        model
  in
  let tracker = ref None in
  let release_tracker () =
    Option.iter Skeleton.stop !tracker;
    tracker := None
  in
  let track () =
    let task =
      match !tracker with
      | Some t -> t
      | None ->
          log "initialisation du suivi de pose";
          let t = Skeleton.start () in
          tracker := Some t;
          t
    in
    Skeleton.detect task frame;
    task
  in
  let seg = lazy (Seg.create live) in
  let pose_missing_since = ref None and pose_sleeping = ref false in
  let next_presence_check = ref 0. in
  let reset_pose () =
    release_tracker ();
    pose_missing_since := None;
    pose_sleeping := false
  in
  let avatar_pose () =
    let t = now () in
    (* Il suffit d'une silhouette pour relancer le suivi détaillé. *)
    if !pose_sleeping && t >= !next_presence_check then (
      next_presence_check := t +. 0.25;
      let detector = Lazy.force seg in
      ignore (Seg.mask detector frame);
      if detector.coverage >= 0.012 then pose_sleeping := false);
    if !pose_sleeping then None
    else
      let task = track () in
      if Skeleton.present task then (
        pose_missing_since := None;
        Some task)
      else (
        (match !pose_missing_since with
        | None -> pose_missing_since := Some t
        | Some since when t -. since >= 0.8 ->
            release_tracker ();
            pose_missing_since := None;
            pose_sleeping := true;
            next_presence_check := t +. 0.25;
            log "suivi de pose en veille"
        | _ -> ());
        None)
  in
  (* Le flou est recréé quand sa force change dans la fenêtre de réglage. *)
  let blur = ref (Img.blur_create w h ~strength:live.blur) and blur_strength = ref live.blur in
  let comp = Img.compositor (Img.Pool.create 4) ~w ~h ~mw:Seg.size ~mh:Seg.size in
  let result = Img.create w h in
  let fading = Img.create w h and dimmed = Img.create w h in
  (* Personne accordée au fond : gains par canal, lissés dans le temps. *)
  let lit = Img.create w h and light = ref (1., 1., 1.) in
  let flipped = Img.create w h in
  let dim_cache = Img.create w h and dim_key = ref None in
  let seg_ref = Array.make (64 * 36) 0 and seg_primed = ref false and seg_t = ref 0. in
  let mv_max = ref 0. and n_skipped = ref 0 in
  let match_light (bg : Img.t) mask =
    let pr, pg, pb, pw = Img.masked_mean frame mask Seg.size ~inv:false in
    let br, bgr, bb, bw = Img.masked_mean bg mask Seg.size ~inv:true in
    if pw < 64 * 64 * 255 / 50 || bw < 64 * 64 * 255 / 50 then None
    else
      let k = live.match_light in
      let luma r g b = Float.max 8. ((0.299 *. r) +. (0.587 *. g) +. (0.114 *. b)) in
      let yp = luma pr pg pb and yb = luma br bgr bb in
      (* Surtout la luminosité, bornée ; la teinte à peine (10 % au plus). *)
      let l = Float.min 1.25 (Float.max 0.6 ((yb /. yp) ** k)) in
      let tint p b =
        let c = (Float.max 4. b /. yb) /. (Float.max 4. p /. yp) in
        l *. Float.min 1.1 (Float.max 0.9 (c ** (0.4 *. k)))
      in
      let tr = tint pr br and tg = tint pg bgr and tb = tint pb bb in
      let r, g, b = !light and a = 0.05 in
      light := (r +. (a *. (tr -. r)), g +. (a *. (tg -. g)), b +. (a *. (tb -. b)));
      Img.gains frame lit !light;
      Some lit
  in
  let watcher = ref None in
  let ensure_watcher () =
    if !watcher = None
       && (record <> None || (cfg.gestures && (cfg.gesture_map <> [] || Atomic.get bgs.scene_gesture <> None)))
    then
      let resolve key =
        Scene_conf.resolve ~global:cfg.gesture_map ~local:(Atomic.get bgs.scene_gesture) key
      in
      watcher := Some (start_watcher resolve live record w h)
  in
  ensure_watcher ();
  let next_refresh = ref (now () +. 0.5) in
  let out =
    if no_output || (record <> None && not (Sys.file_exists cfg.out_device)) then None
    else if not (Sys.file_exists cfg.out_device) then
      failwith
        (Printf.sprintf
           "%s n'existe pas. Créer la webcam virtuelle :\n\
           \  sudo modprobe v4l2loopback devices=1 video_nr=10 \
            card_label=bgcam exclusive_caps=1\n\
            ou lancer avec --no-output pour essayer sans."
           cfg.out_device)
    else (
      log "sortie sur %s (%dx%d)" cfg.out_device w h;
      Some (Ffi.Out.open_ cfg.out_device w h cfg.fps))
  in

  let preview =
    if ui then (
      let p = Img.create w h in
      Ui.start live ~config_path:(Option.value config ~default:Config.default_path)
        ~backgrounds:bgs.order ~avatars:(List.map fst cfg.avatars) p;
      Some p)
    else None
  in
  let start = now () and n = ref 0 and shown = ref result in
  let tick = ref (now ()) in
  (* Absence : sans personne détectée pendant [absent_delay] s, le fond
     (image, vidéo, scène) baisse jusqu'à [absent_brightness]. *)
  let last_present = ref (now ()) and brightness = ref 1. and away = ref false in
  (* Retour après une absence : la personne reste cachée [teleport_delay] s
     (le temps que la lumière remonte), puis se matérialise en
     [teleport_time] s. [tele_t0] : instant du retour, [infinity] sinon. *)
  let tele_t0 = ref infinity in
  let fx_mask = Ffi.bytes8 (Seg.size * Seg.size) in
  let report () =
    let dt = now () -. start in
    log "%d trames en %.1f s (%.1f i/s), fond %s" !n dt (float !n /. dt) bgs.current
  in
  (* Ctrl-C ou SIGTERM : la boucle s'arrête proprement à la trame suivante,
     quel que soit le domaine qui reçoit le signal. *)
  let stop = Atomic.make false in
  List.iter
    (fun s -> Sys.set_signal s (Sys.Signal_handle (fun _ -> Atomic.set stop true)))
    [ Sys.sigint; Sys.sigterm ];
  (* bgcam-watch signale la présence (SIGUSR1) ou l'absence (SIGUSR2) de
     lecteur sur la webcam virtuelle ; au repos la webcam est libérée. *)
  let active = Atomic.make true and idle = ref false in
  Sys.set_signal Sys.sigusr1 (Sys.Signal_handle (fun _ -> Atomic.set active true));
  Sys.set_signal Sys.sigusr2 (Sys.Signal_handle (fun _ -> Atomic.set active false));
  (if record = None && not no_output then
     match pidfile () with
     | Some p -> (
         let me = string_of_int (Unix.getpid ()) in
         try
           Out_channel.with_open_text p (fun oc -> output_string oc (me ^ "\n"));
           at_exit (fun () ->
               try
                 if String.trim (In_channel.with_open_text p In_channel.input_all) = me then
                   Sys.remove p
               with Sys_error _ -> ())
         with Sys_error _ -> ())
     | None -> ());
  while
       (not (Atomic.get stop))
       && (match max_frames with Some m -> !n < m | None -> true)
       && not (match !watcher with Some wt -> Atomic.get wt.finished | None -> false)
     do
       if now () >= !next_refresh then (
         next_refresh := now () +. 0.5;
         refresh_selected bgs;
         ensure_watcher ());
       let want_idle =
         (not (Atomic.get active)) && Option.is_some !idle_ctl
       in
       if want_idle && not !idle then (
         Option.iter (fun (suspend, _) -> suspend ()) !idle_ctl;
         pause_backgrounds bgs;
         reset_pose ();
         idle := true;
         live.standby <- true;
         log "aucun lecteur : webcam libérée");
       if !idle && not want_idle then (
         match !idle_ctl with
         | Some (_, resume) when resume () ->
             resume_backgrounds bgs w h;
             idle := false;
             live.standby <- false;
             last_present := now ();
             tick := now ();
             log "lecteur présent : webcam rouverte"
         | _ -> Unix.sleepf 1.);
       if !idle then Unix.sleepf 0.1
       else if next_frame () then begin
         Option.iter
           (fun wt ->
             offer wt frame;
             Option.iter (gesture_apply bgs live) (Atomic.exchange wt.gesture None))
           !watcher;
         Option.iter (fun name -> apply bgs name; ensure_watcher ()) (Atomic.exchange live.request None);
         if live.blur <> !blur_strength then (
           blur_strength := live.blur;
           blur := Img.blur_create w h ~strength:live.blur);
         let blur = !blur in
         (* Décider une fois par trame. En mode squelette la caméra ne
            fournit que les articulations, même en mode brut ou flou. *)
         let avatar =
           match live.avatar with
           | Config.Camera -> reset_pose (); None
           | style -> Some (style, avatar_pose ())
         in
         (match avatar with
         | Some (Config.Model name, _) ->
             Avatar_model.refresh (model name) ~warn:(log "%s")
         | _ -> ());
         let coverage =
           match avatar with
           | Some (_, task) -> if Option.is_some task then 1. else 0.
           | None -> (Lazy.force seg).coverage
         in
         let delay, duration = teleport_settings bgs in
         (* Absence : sans personne détectée (silhouette sous 3 % de l'image à
            la trame précédente) pendant [absent_delay] s, le fond baisse vers
            [absent_brightness] en 1,5 s, et remonte en 1 s au retour. *)
         (let t = now () and dt = now () -. !tick in
          live.presence <- coverage;
          if coverage > 0.03 then last_present := t;
          let absent = t -. !last_present > live.absent_delay in
          if absent <> !away then (
            away := absent;
            tele_t0 := if absent || delay < 0. then infinity else t;
            (match Hashtbl.find_opt bgs.loops bgs.current with
            | Some (Scene sc) ->
                Option.iter (scene_want sc w h) (if absent then sc.on_absent else sc.on_present)
            | _ -> ());
            log (if absent then "personne absente : fond tamisé" else "personne de retour"));
          let target = if absent then live.absent_brightness else 1. in
          brightness :=
            if target < !brightness then Float.max target (!brightness -. (dt /. 1.5))
            else Float.min target (!brightness +. dt));
         (* Fond image ou vidéo, assombri si besoin (présence ou absence) dans
            une copie : ni la personne ni les zones du masque de la scène ne
            sont touchées. *)
         let full ?keep ?(static = false) ?(dim = true) (img : Img.t) =
           let brightness = if dim then !brightness else 1. in
           let img =
             if brightness > 0.999 && live.brightness > 0.999 then img
             else if static then (
               (* Image fixe : l'assombrissement ne change que si ses
                  paramètres changent, on le garde d'une trame à l'autre. *)
               let key = (img, keep, brightness, live.brightness, live.absent_warm) in
               let same =
                 match !dim_key with
                 | Some (i, k, b, g, w) ->
                     let i', k', b', g', w' = key in
                     i == i'
                     && (match (k, k') with
                        | None, None -> true
                        | Some a, Some b -> a == b
                        | _ -> false)
                     && b = b' && g = g' && w = w'
                 | None -> false
               in
               if not same then (
                 Bigarray.Array1.blit img.d dim_cache.d;
                 Img.dim ?keep ~gain:live.brightness dim_cache brightness
                   ~warm:live.absent_warm;
                 dim_key := Some key);
               dim_cache)
             else (
               Bigarray.Array1.blit img.d dimmed.d;
               Img.dim ?keep ~gain:live.brightness dimmed brightness ~warm:live.absent_warm;
               dimmed)
           in
           (* Fond retourné (pas la personne). *)
           if live.flip_h || live.flip_v then (
             Img.flip img flipped ~h:live.flip_h ~v:live.flip_v;
             Img.Full flipped)
           else Img.Full img
         in
         (shown :=
            match bgs.current with
            | "none" when Option.is_none avatar -> frame
            | name ->
                let draw =
                  match avatar with
                  | Some (style, task) ->
                    seg_primed := false;
                    tele_t0 := infinity;
                    (fun bg ->
                      (match bg with
                      | Img.Full img -> Bigarray.Array1.blit img.d result.d
                      | Img.Small _ -> Bigarray.Array1.fill result.d 28);
                      Option.iter (fun task ->
                        match style with
                        | Config.Santa -> Santa.draw task result
                        | Config.Skeleton -> Skeleton.draw task result
                        | Config.Model name -> Avatar_model.draw (model name) task result
                        | Config.Camera -> ()) task)
                  | None ->
                    let seg = Lazy.force seg in
                    let seg_mask =
                      let t = now () in
                      let mv = motion frame seg_ref ~store:false in
                      let skip =
                        !skip_thr > 0. && !seg_primed && mv < !skip_thr
                        && t -. !seg_t < max_reuse
                      in
                      if !debug_motion then (
                        if skip then incr n_skipped;
                        mv_max := Float.max !mv_max mv;
                        if !n mod 60 = 59 then (
                          log "mouvement max %.2f (sur 60 trames), segmentations sautées %d/60"
                            !mv_max !n_skipped;
                          mv_max := 0.;
                          n_skipped := 0));
                      if skip then seg.mask
                      else (
                        ignore (motion frame seg_ref ~store:true);
                        seg_primed := true;
                        seg_t := t;
                        Seg.mask seg frame)
                    in
                    (* Phase de téléportation : [p] vaut None hors effet, sinon
                         l'avancement (< 0 : encore caché). *)
                    let tele =
                      teleport_phase ~delay ~duration ~away:!away ~start:tele_t0 (now ())
                    in
                    let mask =
                      match tele with
                      | None -> seg_mask
                      | Some p when p < 0. ->
                          Bigarray.Array1.fill fx_mask 0;
                          fx_mask
                      | Some p ->
                          Img.teleport_mask ~size:Seg.size p !n seg_mask fx_mask;
                          fx_mask
                    in
                    (fun bg ->
                      let fg =
                        match bg with
                        | Img.Full b when live.match_light > 0.01 -> (
                            match match_light b mask with Some l -> l | None -> frame)
                        | _ ->
                            light := (1., 1., 1.);
                            frame
                      in
                      Img.composite comp ~fg ~bg ~mask ~dst:result;
                      match tele with
                      | Some p when p >= 0. -> Img.teleport_glow comp result seg_mask p !n
                      | _ -> ())
                in
                (if name = "blur" || name = "none" then (
                   if Option.is_none avatar then Img.blur_update blur frame;
                   draw (Img.Small blur.small))
                 else
                   match Hashtbl.find bgs.loops name with
                   | Loop l ->
                       draw
                         (full ~static:(Array.length l.frames = 1)
                            (loop_frame l (now () -. bgs.since)))
                   | Video (_, r) ->
                       (* La trame ne doit pas changer pendant la composition. *)
                       let v = Option.get !r in
                       draw (Mutex.protect v.vm (fun () -> full v.front))
                   | Scene sc -> (
                       scene_tick sc w h;
                       match sc.player with
                       | Some v when Atomic.get v.primed ->
                           let keep = sc.keep and dim = sc.on_absent = None in
                           let bg =
                             Mutex.protect v.vm (fun () ->
                                 let k = (now () -. sc.fade_t0) /. fade_time in
                                 match sc.fade_from with
                                 | Some from when k < 1. ->
                                     Img.blend from v.front k fading;
                                     full ?keep ~dim fading
                                 | _ -> full ?keep ~dim ~static:(v.pid = 0) v.front)
                           in
                           draw bg
                       | _ ->
                           (* Avant la première trame : le flou. *)
                           if Option.is_none avatar then Img.blur_update blur frame;
                           draw (Img.Small blur.small)));
                result);
         Option.iter (fun o -> Ffi.Out.write o !shown.d) out;
         Option.iter (fun (p : Img.t) -> Bigarray.Array1.blit !shown.d p.d) preview;
         let t = now () in
         live.fps <- (0.9 *. live.fps) +. (0.1 /. Float.max 1e-3 (t -. !tick));
         tick := t;
         live.current <- bgs.current;
         incr n;
         if !n mod 900 = 0 then report ()
       end
     done;
  Hashtbl.iter
    (fun _ -> function
      | Video (_, { contents = Some v }) -> stop_video v
      | Scene sc -> scene_stop sc
      | _ -> ())
    bgs.loops;
  Option.iter stop_video !video_input;
  release_tracker ();
  if !n > 0 then report ();
  Option.iter (fun path -> Img.save_jpeg path !shown) snapshot

let () =
  let config = ref None and bg = ref None and no_output = ref false in
  let input = ref None and snapshot = ref None and max_frames = ref None in
  let camera = ref None and flip = ref None and avatar_override = ref None in
  let record = ref None and samples = ref 100 and ui = ref false in
  let opt r = Arg.String (fun s -> r := Some s) in
  let spec =
    [
      ("--config", opt config, "FICHIER  configuration (défaut : " ^ Config.default_path ^ ")");
      ("--bg", opt bg, "NOM  fond de départ : blur, none, un nom configuré ou un chemin (image, vidéo, dossier de scène)");
      ("--no-output", Arg.Set no_output, " n'écrit pas sur la webcam virtuelle");
      ("--camera", opt camera, "DEV  webcam à lire (défaut : [camera] device, /dev/video0)");
      ("--flip", opt flip, "SENS  retourne le fond (pas la personne) : none, horizontal (miroir), vertical (haut/bas) ou both");
      ("--input", opt input, "FICHIER  vidéo (lue en boucle) ou image JPEG traitée à la place de la webcam");
      ("--snapshot", opt snapshot, "JPEG  enregistre la dernière trame produite (essais)");
      ("--avatar", Arg.String (fun name -> avatar_override := Some (Config.parse_avatar name)),
       "NOM|DOSSIER  sélectionne un avatar animé");
      ("--skeleton", Arg.Unit (fun () -> avatar_override := Some Config.Skeleton),
       " remplace la personne par un squelette animé");
      ("--santa", Arg.Unit (fun () -> avatar_override := Some Config.Santa),
       " remplace la personne par un Père Noël animé");
      ("--ui", Arg.Set ui, " ouvre la fenêtre de réglage (aperçu et réglages en direct)");
      ("--skip-seg", Arg.Set_float skip_thr, "SEUIL ne resegmente pas si le mouvement (écart moyen de vert sur 0..255, pire cellule) est sous SEUIL (0 : désactivé ; le bruit de la caméra donne 2 à 6 selon la lumière, essayer 8)");
      ("--debug-motion", Arg.Set debug_motion, " journalise le mouvement mesuré et les segmentations sautées");
      ("--debug-gestures", Arg.Set debug_gestures, " journalise ce que voit la reconnaissance de gestes");
      ("--record", opt record, "NOM  enregistre un geste personnel puis s'arrête");
      ("--samples", Arg.Set_int samples, "N  nombre d'exemples à enregistrer (défaut : 100)");
      ("--frames", Arg.Int (fun i -> max_frames := Some i), "N  s'arrête après N trames (essais)");
    ]
  in
  Arg.parse (Arg.align spec)
    (fun a -> raise (Arg.Bad ("argument inattendu : " ^ a)))
    "bgcam [options]";
  try
    run ~avatar_override:!avatar_override ~config:!config ~bg:!bg ~camera:!camera ~flip:!flip ~no_output:!no_output ~input:!input
      ~snapshot:!snapshot ~max_frames:!max_frames ~ui:!ui
      ~record:
        (Option.map
           (fun name ->
             if not (Custom.valid_name name) then
               failwith "nom de geste : lettres, chiffres, _ et - seulement";
             { name; samples = max 1 !samples })
           !record)
  with Failure msg ->
    prerr_endline ("bgcam: " ^ msg);
    exit 1
