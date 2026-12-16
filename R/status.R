#' Set reading state for papers
#'
#' Arguments left `NULL` are not changed. Saves `status.csv`.
#'
#' @param lib A `glr_library`.
#' @param keys Character; BibTeX keys.
#' @param read_status One of `"unread"`, `"skimmed"`, `"read"`.
#' @param print_status One of `"unprinted"`, `"printed"`.
#' @param priority Integer.
#' @param tags Character; separate multiple tags with `";"`.
#'
#' @return The `glr_library`, invisibly.
#'
#' @export
glr_set <- function(
	lib,
	keys,
	read_status = NULL,
	print_status = NULL,
	priority = NULL,
	tags = NULL
){
	unknown <- setdiff(keys, lib$entries$key)
	if(length(unknown)){
		cli::cli_abort("Not in {.file library.bib}: {unknown}")
	}

	# Allowed values live here, in match.arg(). Edit them to change the vocabulary.
	vals <- list(
		read_status = if(!is.null(read_status)){
			match.arg(read_status, c("unread", "skimmed", "read"))
		},
		print_status = if(!is.null(print_status)){
			match.arg(print_status, c("unprinted", "printed"))
		},
                priority = if(!is.null(priority)){
			as.integer(priority)
		},
		tags = tags
	)
	vals <- vals[!vapply(X = vals, FUN = is.null, FUN.VALUE = logical(1L))]
	if(!length(vals)){
		return(invisible(lib))
	}

	# ensure_status() guarantees every key has a row; set() updates them in place
	set(
		x = lib$status,
		i = chmatch(keys, lib$status$key),
		j = names(vals),
		value = vals
	)
	write_status(lib)
	invisible(lib)
}
