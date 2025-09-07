(lang dune 3.19)

(name terminal-plotter)

(generate_opam_files true)

(source
 (github mtelvers/terminal-plotter))

(authors "Mark Elvers <mark.elvers@tunbury.org>")

(maintainers "Mark Elvers <mark.elvers@tunbury.org>")

(license MIT)

(package
 (name terminal-plotter)
 (synopsis "A terminal-based data plotting application built with Notty")
 (description "terminal-plotter is a real-time terminal plotting application that reads data files and displays interactive charts, built using the Notty terminal library. Features include periodic file monitoring, automatic data parsing, and responsive chart visualization.")
 (depends ocaml logs cmdliner notty unix)
 (tags
  ("tui" "terminal" "plotting" "data-visualization" "notty")))

; See the complete stanza docs at https://dune.readthedocs.io/en/stable/reference/dune-project/index.html
