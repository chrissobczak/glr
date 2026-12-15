#' Add papers to a library
#'
#' Fetches each paper from OpenAlex (via openalexR) and stores it with its full
#' reference list and a BibTeX entry in `bib/<id>.bib`. Papers it references
#' that aren't in the library yet are added
#' as frontier rows (`in_library = FALSE`). Adding a paper that is already a
#' frontier row promotes it into the library.
#' The library is saved afterwards.
#'
#' @param lib A `glr_library`.
#' @param id Character; DOIs (bare or doi.org URLs) or OpenAlex IDs.
#' @param edit_bib Logical; open each new paper's bib file in your editor.
#' 	Defaults to `TRUE` in interactive sessions.
#'
#' @return The updated `glr_library`, invisibly. Reassign it: `lib <- glr_add(lib, ...)`.
#'
#' @export
glr_add <- function(lib, id, edit_bib = interactive()){
	input <- openalex_classify(id)
	works <- openalex_fetch(openalex = input$openalex, doi = input$doi)
	new <- rbindlist(lapply(X = works, FUN = openalex_work_row))

	# Warn about inputs OpenAlex returned nothing for
	# DOIs are case-insensitive
	not_found <- c(
		setdiff(input$openalex, new$id),
		setdiff(tolower(input$doi), tolower(new$doi))
	)

	if(length(not_found)){
		cli::cli_warn("Not found in OpenAlex: {not_found}")
	}

	# Skip papers already in the library, and duplicates within input
	library_ids <- lib$papers$id[lib$papers$in_library %in% TRUE]
	already <- new$id %chin% library_ids
	if(any(already)){
		cli::cli_inform("Already in library, skipping: {new$id[already]}")
	}

	keep <- !already & !duplicated(new$id)
	new <- new[keep]
	works <- works[keep]
	if(!nrow(new)){
		return(invisible(lib))
	}

	# Reading-state defaults for newly added papers
	set(
		x = new,
		j = c(
			"in_library",
			"download_status",
			"print_status",
			"read_status",
			"priority",
			"tags",
			"added"
		),
		value = list(
			TRUE,
			NA_character_,
			"unprinted",
			"unread",
			NA_integer_,
			NA_character_,
			as.IDate(Sys.Date())
		)
	)
	new_edges <- openalex_edges(works)

	# Papers the new papers reference
	stub_ids <- setdiff(unique(new_edges$to), c(lib$papers$id, new$id))
	stub_works <- openalex_fetch(openalex = stub_ids)
	stubs <- rbindlist(
		lapply(
			X = stub_works,
			FUN = openalex_work_row
		)
	)

	if(nrow(stubs)){
		set(
			x = stubs,
			j = "in_library",
			value = FALSE
		)
	}

	# Every fetched paper keeps full reference list
	# Edges to papers without a row are stored but ignored by glr_graph()
	# and glr_view()
	edges <- unique(
		rbindlist(
			list(
				lib$edges,
				new_edges,
				openalex_edges(stub_works)
			),
			use.names = TRUE
		)
	)

	# Drop frontier rows that are being promoted and append
	# fill = NA gives stubs NA for reading-state columns ...
	papers <- lib$papers[!(lib$papers$id %chin% new$id)]
	papers <- rbindlist(
		list(
			papers,
			new,
			stubs
		),
		use.names = TRUE,
		fill = TRUE
	)

	lib <- new_glr_library(lib$path, papers, edges)

	# Bib files first, then the CSVs
	write_bibs(lib, works)
	glr_write(lib)

	if(edit_bib){
		glr_edit_bib(lib, new$id)
	}
	invisible(lib)
}
