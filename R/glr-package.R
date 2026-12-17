#' glr: Graphical Literature Review
#'
#' Organize a literature review as a citation graph.
#' Papers are vertices and citations are edges.
#'
#' @section Library layout:
#' * `library.bib`: the source of truth. The `library.bib` file is a master
#' 	BibTeX file that defined the set of papers included in your library.
#' 	OpenAlex IDs are added to the entries to link DOI to OpenAlex and
#' 	retrieve cited and citing works. An entry's `openalex = {W...}` field
#' 	links it to OpenAlex; `openalex = {none}` marks a paper known to be
#' 	absent from OpenAlex.
#' * `status.csv`: reading state, one row per key.
#' * `cache/`: OpenAlex data for library papers, their sources (works they cite
#' 	and leading papers (works citing them), plus `synced.csv`, when
#' 	each library paper was last fetched. Safe to delete
#' 	because it can be regenerated with [glr_sync_sources()] and
#' 	[glr_sync_leading()].
#' * `pdfs/<key>.pdf`, `supp/<key>/`, `notes/<key>.md`.
#'
#' @section Workflow:
#' 1. [glr_init()] creates (or completes) a library directory; [glr_open()] loads it.
#' 2. Add papers by editing `library.bib`. [glr_link()] writes OpenAlex IDs into
#' 	entries with a DOI; [glr_sync_sources()] fetches new papers and the works
#' 	they cite. Run [glr_sync_leading()] every so often to fetch new works
#' 	citing your library as new ones appear.
#' 3. [glr_set()] records reading state.
#' 4. [glr_sources()], [glr_leading()], [glr_view()] and [glr_app()] help locate
#' 	yourself in the literature and find what to read next.
"_PACKAGE"

## usethis namespace: start
#' @importFrom data.table .N %chin% as.IDate chmatch data.table fifelse fread fwrite rbindlist set setDT setcolorder setorderv
#' @importFrom rlang abort %||%
## usethis namespace: end

## mockable bindings: start
## mockable bindings: end
NULL
