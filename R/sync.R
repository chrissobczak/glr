#' Fetch library papers and their sources
#'
#' Fetches each 'new' library paper, with its reference list,
#' and then the information for those papers. Entries without
#' an `openalex` field in `library.bib` are skipped. Run
#' [glr_link()] first.
#'
#' @param lib A `glr_library`.
#'
#' @return The updated `glr_library`, invisibly. Reassign it:
#' `lib <- glr_sync_sources(lib)`.
#'
#' @seealso [glr_sync_leading()] for the works citing your library.
#'
#' @export
glr_sync_sources <- function(lib){
	oa <- resolve_openalex(lib)
	oa <- unique(oa[!is.na(oa)])
	todo <- setdiff(oa, lib$synced$id[!is.na(lib$synced$sources)])

	if(length(todo)){
		works <- openalex_fetch(openalex = todo)
		lib <- cache_add(lib, works)
		fetched <- openalex_short_id(
			vapply(
				X = works,
				FUN = function(w){ w$id },
				FUN.VALUE = character(1L)
			)
		)
		lib <- mark_synced(lib, ids = intersect(todo, fetched), what = "sources")

		# OpenAlex sometimes merges duplicate works, so an old ID can come back under
		# a new one
		missing <- setdiff(todo, fetched)
		if(length(missing)){
			keys <- lib$entries$key[resolve_openalex(lib) %chin% missing]
			cli::cli_warn("OpenAlex returned nothing for the {.field openalex} field of: {keys}. Check the IDs or manually enter {.code openalex = {none}}.")
		}
	}else{
		cli::cli_inform("No new sources to sync.")
		return(invisible(lib))
	}

	# Sources not cached yet: all of them the first time, then new papers
	cited <- lib$edges$to[lib$edges$from %chin% oa]
	lib <- cache_add(lib, openalex_fetch(openalex = setdiff(cited, lib$works$id)))

	write_cache(lib)
	invisible(lib)
}

#' Fetch works citing library papers
#'
#' Searches OpenAlex for leading papers: the 'new' works citing each library paper.
#' New citiations continue to appear, so running this on some frequency; papers searched
#' within the last `refresh` days are skipped. Only a leading paper's links to your
#' library are kept, not its whole reference list.
#'
#' @param lib A `glr_library`.
#' @param refresh Integer; search again for papers last searched more than this
#' 	many days ago. `0` searches every paper.
#'
#' @return The updated `glr_library`, invisibly. Reassign it:
#' `lib <- glr_sync_leading(bib)`.
#'
#' @seealso [glr_sync_sources()] for the works your library cites.
#'
#' @export
glr_sync_leading <- function(lib, refresh = 30L){
	oa <- resolve_openalex(lib)
	oa <- unique(oa[!is.na(oa)])
	today <- as.IDate(Sys.Date())
	recent <- lib$synced$id[
		!is.na(lib$synced$leading) &
		lib$synced$leading > (today - refresh)
	]
	todo <- setdiff(oa, recent)
	if(!length(todo)){
		cli::cli_inform("Every library paper was searched in the last {refresh} day{?s}.")
		return(invisible(lib))
	}

	cli::cli_inform("Searching for works citing {length(todo)} library paper{?s}.")
	# The OpenAlex API accepts at most 100 values in one filter, so ask in groups of 50
	for(ids in split(todo, ceiling(seq_along(todo) / 50))){
		lib <- cache_add(lib, openalex_call(cites = ids), keep_to = oa)
	}

	# A search that found nothing still counts as done
	lib <- mark_synced(lib, ids = todo, what = "leading")

	write_cache(lib)
	invisible(lib)
}

# Add fetched works and their references to the cache (in memory only).
# keep_to, if given, keeps only edges pointing at those OpenAlex IDs.
cache_add <- function(lib, works, keep_to = NULL){
	if(!length(works)){
		return(lib)
	}
	rows <- rbindlist(lapply(X = works, FUN = openalex_work_row))
	edges <- openalex_edges(works)
	if(!is.null(keep_to) && nrow(edges)){
		edges <- edges[edges$to %chin% keep_to]
	}
	# New rows first, so unique() keeps the freshest citation counts
	lib$works <- unique(rbindlist(list(rows, lib$works), use.names = TRUE), by = "id")
	lib$edges <- unique(rbindlist(list(lib$edges, edges), use.names = TRUE))
	return(lib)
}

# Record today as when info was fetched
mark_synced <- function(lib, ids, what){
	new <- setdiff(ids, lib$synced$id)
	if(length(new)){
		blank <- data.table(
			id = new,
			sources = as.IDate(NA_character_),
			leading = as.IDate(NA_character_)
		)
		lib$synced <- rbindlist(list(lib$synced, blank), use.names = TRUE)
	}
	set(
		x = lib$synced,
		i = chmatch(ids, lib$synced$id),
		j = what,
		value = as.IDate(Sys.Date())
	)
	return(lib)
}
