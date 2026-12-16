#' Fetch OpenAlex data for the library
#'
#' Looks up every entry in `library.bib` that has a DOI or an `openalex`
#' field but no cached OpenAlex data, stores its references, and fetches
#' the papers it references as frontier papers. Run it after adding entries
#' by hand. Only missing data is fetched.
#'
#' @param lib A `glr_library`.
#'
#' @return The updated `glr_library`, invisibly. Reassign it: `lib <- glr_sync(lib)`.
#'
#' @export
glr_sync <- function(lib){
	oa <- resolve_openalex(lib)
	lib <- cache_add(lib, openalex_fetch(openalex = setdiff(oa[!is.na(oa)], lib$works$id)))

	# OpenAlex sometimes merges duplicate works, so an old ID can come back under a new one
	missing <- !is.na(oa) & !(oa %chin% lib$works$id)
	if(any(missing)){
		cli::cli_warn("OpenAlex returned nothing for the {.field openalex} field of: {lib$entries$key[missing]}. Check the IDs.")
	}

	# Papers that library papers cite become frontier papers
	cited <- lib$edges$to[lib$edges$from %chin% oa]
	lib <- cache_add(lib, openalex_fetch(openalex = setdiff(cited, lib$works$id)))

	write_cache(lib)
	invisible(lib)
}

# Add fetched works and all their references to the cache (in memory only)
cache_add <- function(lib, works){
	if(!length(works)){
		return(lib)
	}
	rows <- rbindlist(lapply(X = works, FUN = openalex_work_row))
	lib$works <- unique(rbindlist(list(lib$works, rows), use.names = TRUE), by = "id")
	lib$edges <- unique(rbindlist(list(lib$edges, openalex_edges(works)), use.names = TRUE))
	return(lib)
}
