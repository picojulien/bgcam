(* bgcam-watch : signale à bgcam s'il y a un lecteur sur la webcam virtuelle.

   Un lecteur est un autre processus qui a le périphérique ouvert et mappé en
   mémoire (il capture vraiment : un navigateur qui ne fait que lister les
   caméras l'ouvre sans le mapper). bgcam reçoit SIGUSR1 quand un lecteur
   apparaît et SIGUSR2 après [delay] secondes sans lecteur ; il libère alors
   la vraie webcam. L'état est renvoyé périodiquement : un signal perdu, ou un
   bgcam relancé, se rattrape tout seul. *)

let log fmt =
  Printf.ksprintf
    (fun s ->
      let tm = Unix.localtime (Unix.time ()) in
      Printf.eprintf "bgcam-watch %02d:%02d:%02d: %s\n%!" tm.tm_hour tm.tm_min tm.tm_sec s)
    fmt

let default_pidfile () =
  match Sys.getenv_opt "XDG_RUNTIME_DIR" with
  | Some d -> Filename.concat d "bgcam.pid"
  | None -> "/tmp/bgcam.pid"

(* Le processus [pid] a-t-il [device] ouvert ? *)
let has_open device pid =
  match Sys.readdir (Printf.sprintf "/proc/%d/fd" pid) with
  | exception Sys_error _ -> false
  | fds ->
      Array.exists
        (fun fd ->
          match Unix.readlink (Printf.sprintf "/proc/%d/fd/%s" pid fd) with
          | target -> target = device
          | exception Unix.Unix_error _ -> false)
        fds

(* …et mappé en mémoire (flux en cours) ? *)
let has_mapped device pid =
  match In_channel.with_open_text (Printf.sprintf "/proc/%d/maps" pid) In_channel.input_all with
  | exception Sys_error _ -> false
  | maps ->
      List.exists (String.ends_with ~suffix:device) (String.split_on_char '\n' maps)

(* Processus lecteurs, hors [skip] (bgcam, qui écrit). *)
let readers ~device ~any_open ~skip =
  let self = Unix.getpid () in
  Sys.readdir "/proc" |> Array.to_list |> List.filter_map int_of_string_opt
  |> List.filter (fun pid ->
         pid <> self && pid <> skip && has_open device pid && (any_open || has_mapped device pid))

let read_pid path =
  match In_channel.with_open_text path In_channel.input_all with
  | exception Sys_error _ -> None
  | s -> (
      match int_of_string_opt (String.trim s) with
      | Some pid when pid > 0 -> (
          (* Le processus existe-t-il encore ? *)
          match Unix.kill pid 0 with
          | () -> Some pid
          | exception Unix.Unix_error (Unix.EPERM, _, _) -> Some pid
          | exception Unix.Unix_error _ -> None)
      | _ -> None)

let () =
  let device = ref "/dev/video10" and pidfile = ref (default_pidfile ()) in
  let delay = ref 5. and interval = ref 1. and resend = ref 5. in
  let any_open = ref false and once = ref false in
  let spec =
    [
      ("--device", Arg.Set_string device, "DEV  webcam virtuelle surveillée (défaut : /dev/video10)");
      ("--pidfile", Arg.Set_string pidfile, "FICHIER  où bgcam écrit son PID (défaut : $XDG_RUNTIME_DIR/bgcam.pid)");
      ("--delay", Arg.Set_float delay, "S  secondes sans lecteur avant le repos (défaut : 5)");
      ("--interval", Arg.Set_float interval, "S  période de surveillance (défaut : 1)");
      ("--resend", Arg.Set_float resend, "S  période de renvoi de l'état à bgcam (défaut : 5)");
      ("--any-open", Arg.Set any_open, " compte tout processus qui a le périphérique ouvert, même sans flux");
      ("--once", Arg.Set once, " affiche les lecteurs actuels et s'arrête (essais)");
    ]
  in
  Arg.parse (Arg.align spec)
    (fun a -> raise (Arg.Bad ("argument inattendu : " ^ a)))
    "bgcam-watch [options]";
  let skip () = Option.value (read_pid !pidfile) ~default:0 in
  let scan () = readers ~device:!device ~any_open:!any_open ~skip:(skip ()) in
  if !once then begin
    let r = scan () in
    Printf.printf "%d lecteur(s) sur %s : %s\n" (List.length r) !device
      (String.concat " " (List.map string_of_int r));
    exit (if r = [] then 1 else 0)
  end;
  (* État déclaré à bgcam : true = actif (SIGUSR1), false = repos (SIGUSR2). *)
  let declared = ref None and target = ref None in
  let last_pid = ref 0 and last_send = ref 0. and empty_since = ref None in
  log "surveille %s (repos après %.0f s sans lecteur)" !device !delay;
  while true do
    let now = Unix.gettimeofday () in
    let r = scan () in
    (if r <> [] then (
       empty_since := None;
       target := Some true)
     else
       let since = match !empty_since with Some t -> t | None -> now in
       empty_since := Some since;
       if now -. since >= !delay then target := Some false);
    (match (!target, read_pid !pidfile) with
    | Some want, Some pid ->
        (* Envoi à chaque changement, à chaque nouveau bgcam, et par
           intervalles pour rattraper un signal perdu. *)
        if !declared <> Some want || pid <> !last_pid || now -. !last_send >= !resend then begin
          (try
             Unix.kill pid (if want then Sys.sigusr1 else Sys.sigusr2);
             if !declared <> Some want || pid <> !last_pid then
               log "%s (bgcam %d, lecteurs : %s)"
                 (if want then "lecteur présent -> actif" else "plus de lecteur -> repos")
                 pid
                 (String.concat " " (List.map string_of_int r))
           with Unix.Unix_error (e, _, _) -> log "envoi à %d impossible : %s" pid (Unix.error_message e));
          declared := Some want;
          last_pid := pid;
          last_send := now
        end
    | _, None ->
        (* bgcam absent : à son retour, l'état sera renvoyé. *)
        declared := None
    | None, _ -> ());
    Unix.sleepf !interval
  done
