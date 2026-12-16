#' Write OpenAlex IDs into library.bib
#'
#' Looks up entries that have a DOI but no `openalex` field and writes the IDs
#' found into `library.bib`, directly after each entry's `@type{key,` line.
#' Nothing else in the file is changed. Warns about entries without a DOI and
#' DOIs OpenAlex doesn't know: add `openalex = {W...}` by hand, or
#' `openalex = {none}` if the paper isn't in OpenAlex.
#'
#' @param lib A `glr_library`.
#' @param ask Logical; ask before looking up and writing.
#'
#' @return The reopened `glr_library`, invisibly. Reassign it: `lib <- glr_link(lib)`.
#'
#' @export
glr_link <- function(lib, ask = interactive()){
        unlinked <- is.na(lib$entries$openalex)
        no_doi <- lib$entries$key[unlinked & is.na(lib$entries$doi)]
        if(length(no_doi)){
                cli::cli_warn("No DOI to look up: {no_doi}. Add {.code openalex = {{W...}}} by hand, or {.code openalex = {{none}}}.")
        }

        todo <- unlinked & !is.na(lib$entries$doi)
        if(!any(todo)){
                return(invisible(lib))
        }
        if(ask && !isTRUE(utils::askYesNo(paste0("Look up ", sum(todo), " DOI(s) in OpenAlex and write the IDs into library.bib?")))){
                return(invisible(lib))
        }

        works <- openalex_fetch(doi = lib$entries$doi[todo])
        rows <- if(length(works)) rbindlist(lapply(X = works, FUN = openalex_work_row)) else works_proto()
        ids <- rows$id[chmatch(lib$entries$doi[todo], tolower(rows$doi))]
        keys <- lib$entries$key[todo]

        if(any(!is.na(ids))){
                bib_add_openalex(
                        file = file.path(lib$path, "library.bib"),
                        keys = keys[!is.na(ids)],
                        ids = ids[!is.na(ids)]
                )
                cli::cli_inform("Linked: {keys[!is.na(ids)]}")
        }
        if(anyNA(ids)){
                cli::cli_warn("DOI not found in OpenAlex: {keys[is.na(ids)]}. Add {.code openalex = {{W...}}} by hand, or {.code openalex = {{none}}}.")
        }

        # Keep what was fetched so glr_sync() doesn't fetch it again
        write_cache(cache_add(lib, works))
        invisible(glr_open(lib$path))
}

# The key on each line that starts an entry ("@article{Key,"), NA on other
# lines. @string, @comment and @preamble aren't entries.
bib_line_keys <- function(lines){
        m <- regmatches(lines, regexec("^\\s*@(\\w+)\\s*\\{\\s*([^,[:space:]]+)\\s*,", lines))
        vapply(
                X = m,
                FUN = function(x){
                        if(!length(x) || tolower(x[2L]) %chin% c("string", "comment", "preamble")){
                                NA_character_
                        }else{
                                x[3L]
                        }
                },
                FUN.VALUE = character(1L)
        )
}

# Insert "openalex = {id}," after each entry's "@type{key," without touching
# anything else, so it works for multi-line and one-line entries alike
bib_add_openalex <- function(file, keys, ids){
        lines <- readLines(file, encoding = "UTF-8", warn = FALSE)
        at <- match(keys, bib_line_keys(lines))
        if(anyNA(at)){
                cli::cli_abort("Can't find where these entries start in {.file library.bib}: {keys[is.na(at)]}. Each {.code @type{{key,} must start a line.")
        }

        end <- attr(regexpr("^\\s*@\\w+\\s*\\{\\s*[^,[:space:]]+\\s*,", lines[at]), "match.length")
        lines[at] <- paste0(
                substr(lines[at], 1L, end),
                "\n\topenalex = {", ids, "},",
                substring(lines[at], end + 1L)
        )

        tmp <- paste0(file, ".tmp")
        writeLines(lines, tmp, useBytes = TRUE)
        file.rename(tmp, file)
}
