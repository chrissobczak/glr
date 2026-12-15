#' glr: Graphical Literature Review, organize your literature review as a citation graph
#'
#' Papers are vertices with reading-state attributes and citations are edges.
#'
#' @section Workflow:
#' 1. [glr_init()] creates a library directory.
#' 2. [glr_open()] loads it.
#' 3. [glr_write()] saves changes.
#'
#' @section Library layout:
#' `papers.csv`, `edges.csv`, `bib/`, `pdfs/`, `supp/`, `scans/`, `notes/`, with files names by OpenAlex ID.
"_PACKAGE"

## usethis namespace: start
#' @importFrom data.table .N %chin% as.IDate chmatch data.table fread fwrite rbindlist set setcolorder setkeyv setorderv
#' @importFrom rlang abort %||%
## usethis namespace: end

## mockable bindings: start
## mockable bindings: end
NULL
