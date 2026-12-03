(lang dune 3.10)

(name bgcam)

(generate_opam_files true)

(package
 (name bgcam)
 (synopsis
  "Webcam virtuelle : détourage, flou ou fond animé, changement de fond par gestes")
 (depends
  (ocaml
   (>= 5.2))
  yojson
  ppx_deriving_yojson))
