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
   image affichée stop - start secondes ; elle débouche sur l'état [to]. *)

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

type t = {
  start : string option; [@default None] (* état de départ, le premier par défaut *)
  states : State.t list;
  transitions : Transition.t list; [@default []]
}
[@@deriving of_yojson]

let load path =
  match of_yojson (Yojson.Safe.from_file path) with
  | Ok c -> c
  | Error e -> failwith (path ^ " : " ^ e)
  | exception Yojson.Json_error e -> failwith (path ^ " : " ^ e)
