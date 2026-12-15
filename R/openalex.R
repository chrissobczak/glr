# Interface between openalexR and this package, letting openalexR manage
# the api calls and everything.

# Fields requested for every paper
openalex_fields <- function(){
	c(
		"id",
		"doi",
		"display_name",
		"publication_year",
		"authorships",
		"referenced_works",
		"type",			# bib entry type
		"primary_location",	# journal / venue name
		"biblio"		# volume, issue, pages
	)
}

openalex_short_id <- function(x){
	sub(
		pattern = "^https://openalex.org/",
		replacement = "",
		x = x
	)
}

# Split user input into OpenAlex IDs and DOIs
openalex_classify <- function(x){
	is_openalex <- grepl(pattern = "^(https://openalex\\.org/)?W\\d+$", x = x)
	is_doi <- grepl(pattern = "^(https?://(dx\\.)?doi\\.org/)?10\\.", x = x)

	unknown <- x[!is_openalex & !is_doi]
	if(length(unknown)){
		cli::cli_abort("Not an OpenAlex ID or DOI: {unknown}")
	}

	list(
		openalex = openalex_short_id(x[is_openalex]),
		doi = sub(
			pattern = "^https?://(dx\\.)?doi\\.org/",
			replacement = "", x = x[is_doi]
		)
	)
}

# Get works as OpenAlex records (list of lists). Order not preserved.
openalex_fetch <- function(
	openalex = character(),
	doi = character()
){
	works <- list()
	if(length(openalex)){
		works <- c(works, openalex_call(identifier = openalex))
	}
	if(length(doi)){
		works <- c(works, openalex_call(doi = doi))
	}
	return(works)
}

# One openalexR call
# `...` is either OpenAlex identifiers of dois
openalex_call <- function(...){
	result <- tryCatch(
		openalexR::oa_fetch(
			entity = "works",
			...,
			options = list(select = openalex_fields()),
			output = "list"
		),
		error = function(e){
			cli::cli_abort("OpenAlex request failed.", parent = e)
		}
	)

	if(is.null(result)){
		return(list())
	}

	if(is.character(result$id)){
		result <- list(result)
	}

	# Drop anything that isn't a usable record
	Filter(
		f = function(work){
			is.character(work$id)
		},
		x = result
	)
}

openalex_work_row <- function(work){
	author_names <- vapply(
		X = work$authorships %||% list(),
		FUN = function(authorship){
			authorship$author$display_name %||% NA_character_
		},
		FUN.VALUE = character(1L)
	)

	data.table(
		id = openalex_short_id(work$id),
		doi = if(is.null(work$doi)) NA_character_ else sub("^https://doi.org/", "", work$doi),
		title = work$display_name %||% NA_character_,
		authors = paste(author_names, collapse = "; "),
		year = as.character(work$publication_year %||% NA_character_)
	)
}

# Raw records to edges, one row per reference (adjacency list?)
openalex_edges <- function(works){
	rbindlist(
		lapply(
			X = works,
			FUN = function(work){
				cited <- openalex_short_id(unlist(work$referenced_works))
				if(!length(cited)){
					return(NULL)
				}
				data.table(
					from = openalex_short_id(work$id),
					to = cited
				)
			}
		)
	)
}

# Fetch works for user input (DOIs and or OpenAlex IDs)
openalex_fetch_input <- function(x){
	input <- openalex_classify(x)
	openalex_fetch(openalex = input$openalex, doi = input$doi)
}

# Short OpenAlex IDs of a list of records
openalex_work_ids <- function(works){
	openalex_short_id(
		vapply(
			X = works,
			FUN = `[[`,
			FUN.VALUE = character(1L),
			"id"
		)
	)
}
