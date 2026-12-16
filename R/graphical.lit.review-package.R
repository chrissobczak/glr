#' glr: Graphical Literature Review, organize your literature review as a citation graph
#'
#' Papers are vertices with reading-state attributes and citations are edges.
#'
#' @section Library layout:
#' * `library.bib`: the source of truth. The `library.bib` file is a master
#' 	BibTeX file that defined the set of papers included in your library.
#' 	OpenAlex IDs are added to the entries to link DOI to OpenAlex and
#' 	retrieve cited and citing works. An entry's `openalex = {W...}` field
#' 	links it to OpenAlex; `openalex = {none}` marks a paper known to be
#' 	absent from OpenAlex.
#' * `status.csv`: reading state, one row per key.
#' * `cache/`: OpenAlex data for library and tangent papers. Safe to delete
#' 	because it can be regenerated with the package [glr_sync()]
#' 	rebuilds it.
#' * `pdfs/<key>.pdf`, `supp/<key>/`, `scans/<key>.pdf`, `notes/<key>.md`.
#'
#' @section Workflow:
#' 1. [glr_init()] creates (or completes) a library directory'; [glr_open()] loads it.
#' 2. Add papers by editing `library.bib` and running [glr_sync()].
#' 3. [glr_set()] records reading state.
#' 4. [glr_view()] show what to read next.
"_PACKAGE"

## usethis namespace: start
#' @importFrom data.table .N %chin% as.IDate chmatch data.table fifelse fread fwrite rbindlist set setDT setcolorder setorderv
#' @importFrom rlang abort %||%
## usethis namespace: end

## mockable bindings: start
## mockable bindings: end
NULL
