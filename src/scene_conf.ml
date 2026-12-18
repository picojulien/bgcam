(* Description d'une scène : le fichier scene.json de son dossier.

   {
     "start": "etoiles",
     "states": [ { "name": "etoiles", "file": "etoiles.png" },
                 { "name": "nebuleuse", "file": "nebuleuse.webm" } ],
     "transitions": [
       { "from": "etoiles", "to": "nebuleuse",
         "steps": [ { "file": "etoiles-nebuleuse.webm", "start": 0, "stop": 10.4 } ] } ]
   }

   Un état est une image fixe ou un clip joué en boucle. Une transition est
   une suite d'étapes jouées une fois, chacune un segment d'un film
   (file, start, stop en secondes ; stop absent : jusqu'à la fin) ou une
   image affichée stop - start secondes ; elle débouche sur l'état [to].

   "on_absent" et "on_present" (facultatifs) nomment l'état que la scène
   rejoint, par sa transition, quand la personne quitte le champ puis y
   revient. La scène gère alors seule l'absence : le fond n'est plus
   tamisé. *)

module State = struct
  type t = { name : string; file : string } [@@deriving of_yojson]
end

module Step = struct
  type t = {
    file : string;
    start : float; [@default 0.]
    stop : float option; [@default None]
  }
  [@@deriving of_yojson]
end

module Transition = struct
  type t = {
    from : string;
    to_ : string; [@key "to"]
    steps : Step.t list;
  }
  [@@deriving of_yojson]
end

module Gesture = struct
  type t = {
    advance : bool; [@default true]
    min_score : float option; [@default None]
    hold : float option; [@default None]
    grace : float; [@default 0.]
  }
  [@@deriving of_yojson]

  let default = { advance = true; min_score = None; hold = None; grace = 0. }
end

type t = {
  teleport_delay : float option; [@default None] (* négatif pour désactiver *)
  teleport_time : float option; [@default None]
  gesture_options : Gesture.t; [@default Gesture.default]
  gesture : string option; [@default None] (* sélection et avance de cette scène *)
  start : string option; [@default None] (* état de départ, le premier par défaut *)
  states : State.t list;
  transitions : Transition.t list; [@default []]
  on_absent : string option; [@default None]
      (* état à rejoindre quand la personne quitte le champ… *)
  on_present : string option; [@default None] (* …et à son retour *)
}
[@@deriving of_yojson]

let load path =
  match of_yojson (Yojson.Safe.from_file path) with
  | Ok c ->
      if not (Option.fold ~none:true ~some:Float.is_finite c.teleport_delay
              && Option.fold ~none:true ~some:(fun t -> Float.is_finite t && t > 0.) c.teleport_time)
      then failwith (path ^ " : paramètres de téléportation invalides");
      let g = c.gesture_options in
      if not (g.grace >= 0. && Option.fold ~none:true ~some:(fun h -> h >= 0.) g.hold
              && Option.fold ~none:true ~some:(fun v -> v >= 0. && v <= 1.) g.min_score)
      then failwith (path ^ " : paramètres du geste invalides");
      c
  | Error e -> failwith (path ^ " : " ^ e)
  | exception Yojson.Json_error e -> failwith (path ^ " : " ^ e)

type binding = (string * (string * Gesture.t)) option

let binding name conf =
  Option.map (fun key -> (key, (name, conf.gesture_options))) conf.gesture

let resolve ~global ~local key =
  let scene = match local with Some (k, value) when k = key -> Some value | _ -> None in
  match List.assoc_opt key global, scene with
  | Some action, Some (name, options) when name = action -> Some (action, options)
  | Some action, _ -> Some (action, Gesture.default)
  | None, binding -> binding
