(lang dune 3.2)

(name tornado)

(version 2026.12.25)

(generate_opam_files true)

(package
 (name tornado)
 (synopsis "BitTorrent client and download manager for Mac OS X")
 (description
  "A BitTorrent client and download manager with a native Cocoa application and a command line.")
 (depends
  (ocaml
   (>= 4.14))
  conf-libcurl)
 (depopts camlkit-gui))
