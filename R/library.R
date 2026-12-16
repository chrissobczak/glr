#' Create or complete a library directory
#'
#' Creates whatever is missing from the layout and never overwrites
#' existing files, so it is safe on a folder that already has a
#' `library.bib` and PDFs.
#'
#' @param path Character; the library directory.
#'
#' @return A `glr_library` object, invisibly.
#'
#' @export
glr_init <- function(path){
	for(d in c("pdfs", "supp", "scans", "notes", "cache")){
		dir.create(file.path(path, d), recursive = TRUE, showWarnings = FALSE)
	}
	bib <- file.path(path, "library.bib")
	if(!file.exists(bib)){
		file.create(bib)
	}
	invisible(glr_open(path))
}

#' Open a library
#'
#' Reads `library.bib`, `status.csv` and `cache/`, then reports
#' problems with [glr_check()]. Entries without a status row get
#' default reading state, saved to `status.csv`.
#'
#' @param path Character; the library directory
#' 	(defaults to the current working directory).
#'
#' @return A `glr_library` object.
#'
#' @export
glr_open <- function(path = '.'){
	bib <- file.path(path, "library.bib")
	if(!file.exists(bib)){
		cli::cli_abort("{.path {path}} is not a glr library (no {.file library.bib}). Create one by writing a {.file library.bib} file and running {.fn glr_init}.")
	}

	lib <- structure(
		list(
			path = normalizePath(path),
			entries = read_library_bib(bib),
			status = read_table(file.path(path, "status.csv"), status_proto()),
			works = read_table(file.path(path, "cache", "works.csv"), works_proto()),
			edges = read_table(file.path(path, "cache", "edges.csv"), edges_proto())
		),
		class = "glr_library"
	)

	lib <- ensure_status(lib)
	glr_check(lib)
	return(lib)
}

#' Check a library for problems
#'
#' Warns about keys that aren't safe as file names, and about status rows and
#' files whose key isn't in `library.bib` (usually a renamed or removed entry).
#' Lists entries with no `openalex` field, entries with no cached OpenAlex
#' data, and entries with no PDF. Duplicate keys are an error, raised when
#' `library.bib` is read.
#'
#' @param lib A `glr_library`.
#'
#' @return `lib`, invisibly.
#'
#' @export
glr_check <- function(lib){
	keys <- lib$entries$key

	dup <- unique(keys[duplicated(keys)])
	if(length(dup)){
		cli::cli_abort("Duplicate keys in {.file library.bib}: {dup}")
	}

	unsafe <- keys[!grepl("^[A-Za-z0-9_.:-]+$", keys)]
	if(length(unsafe)){
		cli::cli_warn("Keys that aren't safe as file names: {unsafe}")
	}

	orphan_status <- setdiff(lib$status$key, keys)
	if(length(orphan_status)){
		cli::cli_warn("Status rows with no entry in {.file library.bib} (renamed or removed?): {orphan_status}")
	}

	# Files are named <key>.<ext>; supp/ holds one folder per key
	for(d in c("pdfs", "scans", "notes", "supp")){
		files <- list.files(file.path(lib$path, d))
		file_keys <- if(d == "supp"){
			files
		}else{
			sub("\\.[^.]*$", "", files)
		}
		orphans <- files[!(file_keys %chin% keys)]
		if(length(orphans)){
			cli::cli_warn("Files in {.path {d}/} with no entry in {.file library.bib}: {orphans}")
		}
	}

	unlinked <- keys[is.na(lib$entries$openalex)]
	if(length(unlinked)){
		cli::cli_inform(c(
			"No {.field openalex} field: {unlinked}",
			"i" = "Run {.fn glr_link} to look them up by DOI, or add {.code openalex = {{none}}} to entries that aren't in OpenAlex."
		))
	}

	oa <- resolve_openalex(lib)
	unsynced <- keys[(is.na(oa) & !is.na(lib$entries$doi)) | (!is.na(oa) & !(oa %chin% lib$works$id))]
	if(length(unsynced)){
		cli::cli_inform("No OpenAlex data for: {unsynced}. Run {.fn glr_sync}.")
	}

	no_pdf <- keys[!has_pdf(lib)]
	if(length(no_pdf)){
		cli::cli_inform("No PDF in {.path pdfs/} for: {no_pdf}")
	}

	invisible(lib)
}

#' @export
print.glr_library <- function(x, ...){
	oa <- resolve_openalex(x)
	n_frontier <- sum(!(x$works$id %chin% oa))
	cli::cli_text("<glr_library> {.path {x$path}}")
	cli::cli_text("{nrow(x$entries)} paper{?s} in library ({sum(oa %chin% x$works$id)} with OpenAlex data, {sum(has_pdf(x))} with PDFs), {n_frontier} frontier paper{?s}")
	invisible(x)
}

# Whether each entry has pdfs/<key>.pdf
has_pdf <- function(lib){
	file.exists(
		file.path(
			lib$path,
			"pdfs",
			paste0(lib$entries$key, ".pdf")
		)
	)
}

# The one place library.bib is parsed. Returns one row per entry; title and
# authors have TeX braces removed for display. DOIs are lowercased for matching.
read_library_bib <- function(file){
	if(!file.size(file)){
		return(entries_proto())
	}

	# rbibutils silently renames duplicate keys (Key -> Keya, Keyb),
	# so look for duplicates in the raw text first
	raw_keys <- bib_line_keys(readLines(file, encoding = "UTF-8", warn = FALSE))
	dup <- unique(raw_keys[!is.na(raw_keys) & duplicated(raw_keys)])
	if(length(dup)){
		cli::cli_abort("Duplicate keys in {.file library.bib}: {dup}")
	}

	entries <- unclass(rbibutils::readBib(file, direct = TRUE))
	if(!length(entries)){
		return(entries_proto())
	}

	# entries is a list named by key, so USE.NAMES = FALSE keeps columns unnamed
	field <- function(name){
		vapply(
			X = entries,
			FUN = function(e){
				gsub("[{}]", "", e[[name]] %||% NA_character_)
			},
			FUN.VALUE = character(1L)
		)
	}
	authors <- vapply(
		X = entries,
		FUN = function(e){
			if(is.null(e$author)) return(NA_character_)
			gsub(
				pattern = "[{}]",
				replacement = "",
				x = paste(
					format(
						e$author,
						include = c("given", "family")
					),
					collapse = "; "
				)
			)
		},
		FUN.VALUE = character(1L)
	)

	# setDT(list(...)), not data.table(...): data.table(key = x) treats `key`
	# as its sort-key argument instead of a column
	setDT(
		list(
			key = vapply(
				X = entries,
				FUN = attr,
				FUN.VALUE = character(1L),
				"key",
				USE.NAMES = FALSE
			),
			title = field("title"),
			authors = authors,
			year = field("year"),
			doi = tolower(sub("^https?://(dx\\.)?doi\\.org/", "", field("doi"))),
			openalex = openalex_short_id(field("openalex"))
		)
	)
}

# Each entry's OpenAlex ID: its openalex field, else its DOI matched in the cache
resolve_openalex <- function(lib){
	oa <- lib$entries$openalex
	oa[tolower(oa) %chin% "none"] <- NA_character_
	return(oa)
}

# Give every entry a status row (defaults, added today) and save if any were added.
# Rows for keys no longer in the bib are kept so a renamed key can be fixed by hand.
ensure_status <- function(lib){
	missing <- setdiff(lib$entries$key, lib$status$key)
	if(length(missing)){
		n <- length(missing)
		new <- setDT(list(
			key = missing,
			read_status = rep("unread", n),
			print_status = rep("unprinted", n),
			priority = rep(NA_integer_, n),
			tags = rep(NA_character_, n),
			added = rep(as.IDate(Sys.Date()), n)
		))
		lib$status <- rbindlist(list(lib$status, new), use.names = TRUE)
		write_status(lib)
	}
	return(lib)
}

write_status <- function(lib){
	write_table(
		lib$status,
		file.path(lib$path, "status.csv")
	)
}

write_cache <- function(lib){
	dir.create(file.path(lib$path, "cache"), showWarnings = FALSE)
	write_table(lib$works, file.path(lib$path, "cache", "works.csv"))
	write_table(lib$edges, file.path(lib$path, "cache", "edges.csv"))
}

# Prototypes define the table schemas. They are functions, not package-level
# constants, because data.table modifies in place and would mutate a shared one.
entries_proto <- function(){
	setDT(list(
		key = character(),
		title = character(),
		authors = character(),
		year = character(),
		doi = character(),
		openalex = character()
	))
}

status_proto <- function(){
	setDT(list(
		key = character(),
		read_status = character(),
		print_status = character(),
		priority = integer(),
		tags = character(),
		added = as.IDate(character())
	))
}

works_proto <- function(){
	data.table(
		id = character(),
		doi = character(),
		title = character(),
		authors = character(),
		year = character()
	)
}

edges_proto <- function(){
	data.table(from = character(), to = character())
}

# Read a CSV with the prototype's column types. A missing file gives an empty table.
read_table <- function(file, proto){
	if(!file.exists(file)){
		return(proto)
	}
	types <- vapply(
		X = proto,
		FUN = function(x){
			class(x)[1L]
		},
		FUN.VALUE = character(1L)
	)
	dates <- names(types)[types == "IDate"]
	types[dates] <- "character"
	dt <- fread(file, colClasses = types, encoding = "UTF-8")

	if(!setequal(names(dt), names(proto))){
		cli::cli_abort("{.path {file}} does not have the expected columns.")
	}
	for(j in dates){
		set(x = dt, j = j, value = as.IDate(dt[[j]]))
	}
	setcolorder(dt, names(proto))
	return(dt)
}

# Write to a temp file then rename, so a crash mid-write can't corrupt the file
write_table <- function(dt, file){
	tmp <- paste0(file, ".tmp")
	fwrite(x = dt, file = tmp)
	file.rename(tmp, file)
}
