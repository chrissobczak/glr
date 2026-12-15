#' Get a BibTeX entry for papers
#'
#' Uses doi.org when the paper has a DOI, if not,
#' builds the entry from its OpenAlex record.
#'
#' @param id Character; DOIs or OpenAlex IDs.
#'
#' @return A named character vector of BibTeX entries, named
#' by OpenAlex ID.
#'
#' @export
glr_bib <- function(id){
	works <- openalex_fetch_input(id)
	bibs <- vapply(
		X = works,
		FUN = bib_from_work,
		FUN.VALUE = character(1L)
	)
	names(bibs) <- openalex_work_ids(works)
	return(bibs)
}

#' Request the BibTeX entry for a DOI from doi.org
#'
#' @param doi Character; the DOI of the paper you want.
#'
#' @return A character of length 1.
#'
#' @export
glr_doi2bib <- function(doi){
	doi <- sub("^https?://(dx\\.)?doi\\.org/", "", doi)
	httr2::request("https://doi.org") |>
	httr2::req_url_path_append(doi) |>
	httr2::req_headers(Accept = "application/x-bibtex") |>
	httr2::req_perform() |>
	httr2::resp_body_string()
}

#' Write a BibTeX entry from OpenAlex metadata
#'
#' Works for papers without a DOI. The key and field names follow
#' the same conventions as doi.org's BibTeX.
#'
#' @param id Character; the OpenAlex IDs or DOIs.
#'
#' @return A named character vector of BibTeX entries named by OpenAleX ID.
#'
#' @export
glr_oa2bib <- function(id){
	works <- openalex_fetch_input(id)
	bibs <- vapply(
		X = works,
		FUN = openalex_work_bib,
		FUN.VALUE = character(1L)
	)
	names(bibs) <- openalex_work_ids(works)
	return(bibs)
}

#' Edit papers' BibTeX entries
#'
#' Opens `bib/<id>.bib` in your editor(`getOption("editor")`, usually `$EDITOR`).
#'
#' @param lib A `glr_library`.
#' @param id Character; OpenAlex IDs.
#'
#' @return The file paths, invisibly.
#'
#' @export
glr_edit_bib <- function(lib, id){
	paths <- bib_path(lib, id)
	missing <- paths[!file.exists(paths)]

	if(length(missing)){
		cli::cli_abort("No bib file: {.path {missing}}")
	}

	utils::file.edit(paths)
	invisible(paths)
}

# bib/<id>.bib inside the library
bib_path <- function(lib, id){
	file.path(
		lib$path,
		"bib",
		paste0(id, ".bib")
	)
}

# Write one bib file per work, named by OpenAlex ID
write_bibs <- function(lib, works){
	paths <- bib_path(lib, openalex_work_ids(works))
	for(i in seq_along(works)){
		writeLines(text = bib_from_work(works[[i]]), con = paths[i])
	}
	invisible(paths)
}

# The generic: doi if there's a DOI and it returns a BibTeX, OpenAlex otherwise
bib_from_work <- function(work){
	if(!is.null(work$doi)){
		entry <- tryCatch(
			trimws(glr_doi2bib(work$doi)),
			error = function(e){
				NULL
			}
		)
		if(!is.null(entry) && startsWith(entry, "@")){
			return(entry)
		}
		cli::cli_inform("No BibTeX from doi.org for {work$doi}; building from OpenAlex")
	}
	openalex_work_bib(work)
}

# Map OpenAlex work type to BibTeX
bib_types <- c(
	article = "article",
	review = "article",
	letter = "article",
	editorial = "article",
	erratum = "article",
	book = "book",
	"book-chapter" = "incollection",
	dissertation = "phdthesis",
	report = "techreport"
)

# Which field holds the venue name for each entry type
bib_venue_fields <- c(
	article = "journal",
	incollection = "booktitle",
	book = "publisher",
	techreport = "institution",
	phdthesis = "school",
	misc = "howpublished"
)

# One raw OpenAlex record to one BibTeX entry
openalex_work_bib <- function(work){
	# NULL or numbers -> character, NULL -> NA
	as_field <- function(x){
		if(is.null(x)){
			NA_character_
		}else{
			as.character(x)
		}
	}

	# OpenAlex gives "First Last"; BibTeX wants "Last, First"
	names <- vapply(
		X = work$authorships %||% list(),
		FUN = function(authorship){
			authorship$author$display_name %||% NA_character_
		},
		FUN.VALUE = character(1L)
	)
	names <- names[!is.na(names)]
	surnames <- sub(pattern = ".* ", replacement = "", x = names)
	given <- ifelse(
		grepl(" ", names),
		sub(pattern = " [^ ]*$", replacement = "", x = names),
		""
	)
	authors <- ifelse(
		nzchar(given),
		paste0(surnames, ", ", given),
		surnames
	)

	# Key like doi.org's: Surname_Year, falling back to the OpenAlex ID
	year <- as_field(work$publication_year)
	key_parts <- c(
		if(length(surnames)){
			surnames[1L]
		}else{
			openalex_short_id(work$id)
		},
		year
	)
	key <- paste(key_parts[!is.na(key_parts)], collapse = "_")

	entry_type <- unname(bib_types[work$type %||% ""])
	if(is.na(entry_type)){
		entry_type <- "misc"
	}

	first_page <- as_field(work$biblio$first_page)
	last_page <- as_field(work$biblio$last_page)
	pages <- if(!is.na(first_page) && !is.na(last_page)){
		paste0(first_page, "\u2013", last_page)
	}else{
		first_page
	}

	doi <- if(is.null(work$doi)){
		NA_character_
	}else{
		sub("^https://doi.org/", "", work$doi)
	}

	fields <- c(
		title = as_field(work$display_name),
		author = if(length(authors)){
			paste(authors, collapse = " and ")
		}else{
			NA_character_
		},
		year = year,
		volume = as_field(work$biblio$volume),
		number = as_field(work$biblio$issue),
		pages = pages,
		DOI = doi,
		url = if(is.na(doi)){
			work$id
		}else{
			paste0("https://doi.org/", doi)
		}
	)
	fields[bib_venue_fields[[entry_type]]] <- as_field(work$primary_location$source$display_name)
	fields <- fields[!is.na(fields) & nzchar(fields)]

	body <- paste0(
		"\t",
		names(fields),
		"={", fields, "}",
		collapse = ",\n"
	)
        paste0("@", entry_type, "{", key, ",\n", body, "\n}")
}
