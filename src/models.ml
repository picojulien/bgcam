(* Modèles MediaPipe, téléchargés une fois dans le cache. *)

let base = "https://storage.googleapis.com/mediapipe-models/"

let cache =
  let root =
    match Sys.getenv_opt "XDG_CACHE_HOME" with
    | Some d when d <> "" -> d
    | _ -> Filename.concat (Sys.getenv "HOME") ".cache"
  in
  Filename.concat root "bgcam"

let sh fmt =
  Printf.ksprintf
    (fun cmd ->
      if Sys.command cmd <> 0 then failwith ("échec de la commande : " ^ cmd))
    fmt

let path name = Filename.concat cache name
let q = Filename.quote

let segmenter () =
  let p = path "selfie_segmenter.tflite" in
  if not (Sys.file_exists p) then (
    prerr_endline "bgcam: téléchargement du modèle de détourage";
    sh "mkdir -p %s && curl -sfL -o %s.part %s && mv %s.part %s" (q cache) (q p)
      (q (base ^ "image_segmenter/selfie_segmenter/float16/latest/selfie_segmenter.tflite"))
      (q p) (q p));
  p

type hands = {
  detector : string;
  landmarks : string;
  embedder : string;
  classifier : string;
}

(* Le fichier .task est une archive zip qui contient deux autres archives. *)
let hands () =
  let dir = path "gesture" in
  let h =
    {
      detector = Filename.concat dir "hand_detector.tflite";
      landmarks = Filename.concat dir "hand_landmarks_detector.tflite";
      embedder = Filename.concat dir "gesture_embedder.tflite";
      classifier = Filename.concat dir "canned_gesture_classifier.tflite";
    }
  in
  if not (Sys.file_exists h.classifier && Sys.file_exists h.detector) then (
    prerr_endline "bgcam: téléchargement des modèles de gestes";
    let task = path "gesture_recognizer.task" in
    sh "mkdir -p %s && curl -sfL -o %s %s" (q dir) (q task)
      (q (base ^ "gesture_recognizer/gesture_recognizer/float16/latest/gesture_recognizer.task"));
    sh "cd %s && unzip -qo %s && unzip -qo hand_landmarker.task && unzip -qo \
        hand_gesture_recognizer.task && rm -f *.task %s"
      (q dir) (q task) (q task));
  h

(* ABI de la bibliothèque C du paquet MediaPipe 1.2.3 Linux x86-64.
   Vérifier aussi le cache avant de charger du code dans le processus. *)
let holistic () =
  let ensure name sha256 url extract =
    let dest = path name in
    let valid p =
      Sys.command ("test -f " ^ q p ^ " && sha256sum < " ^ q p
                   ^ " | grep -q '^" ^ sha256 ^ " '") = 0
    in
    if not (valid dest) then (
      sh "mkdir -p %s" (q cache);
      let tmp = Filename.temp_file ~temp_dir:cache "download" ".part" in
      let out = tmp ^ ".so" in
      Fun.protect
        ~finally:(fun () -> List.iter (fun f -> try Sys.remove f with Sys_error _ -> ()) [tmp; out])
        (fun () ->
          sh "curl --max-time 120 -fsSL -o %s %s" (q tmp) (q url);
          let file =
            if extract then (
              sh "unzip -p %s mediapipe/tasks/c/libmediapipe.so > %s" (q tmp) (q out);
              out)
            else tmp
          in
          if not (valid file) then failwith ("empreinte incorrecte : " ^ name);
          Sys.rename file dest));
    dest
  in
  let lib = ensure "libmediapipe-1.2.3.so"
    "7ce8b23159d3fd4e8b727e35afbfb35f3d45d6bde1ec11cc01c316b3bf469f63"
    "https://files.pythonhosted.org/packages/31/2a/5217e7c5d9984f71fedcc6b33862f6141178ac598d06b0d4b81ea647b9fc/mediapipe-1.2.3-py3-none-manylinux_2_28_x86_64.whl" true in
  let model = ensure "holistic.task"
    "e2dab61191e2dcd0a15f943d8e3ed1dce13c82dfa597b9dd39f562975a50c3f8"
    (base ^ "holistic_landmarker/holistic_landmarker/float16/1/holistic_landmarker.task") false in
  (lib, model)
