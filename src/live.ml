(* Réglages modifiables pendant que bgcam tourne (fenêtre --ui), et état
   montré par cette fenêtre. Lus sans verrou par la boucle vidéo et le
   domaine des gestes : une valeur flottante lue pendant sa modification
   donne l'ancienne ou la nouvelle, ce qui suffit ici. *)

type t = {
  (* détourage *)
  mutable enter : float;
  mutable leave : float;
  mutable rate : float;
  mutable avatar : Config.avatar;
  mutable blur : int;
  (* absence *)
  mutable brightness : float;
  mutable absent_brightness : float;
  mutable absent_delay : float;
  mutable absent_warm : float;
  mutable match_light : float;
  (* retournement du fond *)
  mutable flip_h : bool;
  mutable flip_v : bool;
  (* gestes *)
  mutable hold : float;
  mutable cooldown : float;
  mutable min_score : float;
  mutable max_distance : float;
  (* état, pour l'affichage *)
  mutable seen : string; (* dernière analyse des gestes *)
  mutable fired : string; (* dernier geste déclenché *)
  mutable current : string; (* fond affiché *)
  mutable fps : float;
  mutable standby : bool; (* webcam libérée : personne ne lit la sortie *)
  mutable presence : float; (* part de l'image occupée par la personne *)
  (* demande de fond venue de la fenêtre, appliquée par la boucle vidéo *)
  request : string option Atomic.t;
}

let of_config (c : Config.t) =
  {
    enter = c.seg_enter;
    leave = c.seg_leave;
    rate = c.seg_rate;
    avatar = c.avatar;
    blur = c.blur;
    brightness = c.brightness;
    absent_brightness = c.absent_brightness;
    absent_delay = c.absent_delay;
    absent_warm = c.absent_warm;
    match_light = c.match_light;
    flip_h = List.mem c.flip [ "horizontal"; "h"; "both"; "hv" ];
    flip_v = List.mem c.flip [ "vertical"; "v"; "both"; "hv" ];
    hold = c.hold;
    cooldown = c.cooldown;
    min_score = c.min_score;
    max_distance = c.max_distance;
    seen = "";
    fired = "";
    current = "";
    fps = 0.;
    standby = false;
    presence = 0.;
    request = Atomic.make None;
  }

(* Valeurs à écrire dans le fichier de configuration : section, clé, valeur. *)
let to_config l =
  [
    ("segmentation", "enter", Printf.sprintf "%.2f" l.enter);
    ("segmentation", "leave", Printf.sprintf "%.2f" l.leave);
    ("segmentation", "rate", Printf.sprintf "%.2f" l.rate);
    ("background", "avatar", Printf.sprintf "%S" (Config.avatar_name l.avatar));
    ("background", "blur", string_of_int l.blur);
    ("background", "brightness", Printf.sprintf "%.2f" l.brightness);
    ("background", "absent_brightness", Printf.sprintf "%.2f" l.absent_brightness);
    ("background", "absent_delay", Printf.sprintf "%.1f" l.absent_delay);
    ("background", "absent_warm", Printf.sprintf "%.2f" l.absent_warm);
    ("background", "match_light", Printf.sprintf "%.2f" l.match_light);
    ( "background",
      "flip",
      Printf.sprintf "%S"
        (match (l.flip_h, l.flip_v) with
        | false, false -> "none"
        | true, false -> "horizontal"
        | false, true -> "vertical"
        | true, true -> "both") );
    ("gestures", "hold", Printf.sprintf "%.2f" l.hold);
    ("gestures", "cooldown", Printf.sprintf "%.2f" l.cooldown);
    ("gestures", "min_score", Printf.sprintf "%.2f" l.min_score);
    ("gestures", "max_distance", Printf.sprintf "%.2f" l.max_distance);
  ]
