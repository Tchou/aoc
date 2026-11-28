(lang dune 3.7)

(name aoc)

(generate_opam_files true)

(source
 (github tchou/aoc))

(authors "Kim Nguyễn")

(maintainers "Kim Nguyễn")

(license LICENSE)

(documentation https://url/to/documentation)

(package
 (name aoc)
 (synopsis "Advent of Code Solutions")
 (description "This bundles together solutions for the https://adventofcode.com programming event.")
 (depends (ocaml (>= 5.3)) dune zarith yojson)
 (tags
  (topics "algorithm" "programming")))
