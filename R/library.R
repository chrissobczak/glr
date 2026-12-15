#' Create a new literature review library (project)
#'
#' @param path Character; directory to create.
#'
#' @return A `glr_library` object, invisibly.
#'
#' @export
glr_init <- function(path){
	if(dir.exists(path) && length(list.files(path, all.files = TRUE, no.. = TRUE))){
		cli::cli_abort("{.path {path}} already exists and is not empty.")
	}

	for(d in c("pdfs", "supp", "scans", "notes", "bib")){
		dir.create(file.path(path, d), recursive = TRUE, showWarnings = FALSE)
	}

	lib <- new_glr_library(path, papers_proto(), edges_proto())
	glr_write(lib)
	invisible(lib)
}

#' Open an existing literature review library
#'
#' @param path Character; the library directory
#' 	(defaults to the current working directory)
#'
#' @return A `glr_library` object.
#'
#' @export
glr_open <- function(path = '.'){
	files <- c(
		papers = file.path(path, "papers.csv"),
		edges = file.path(path, "edges.csv")
	)

	if(!all(file.exists(files))){
		cli::cli_abort("{.path {path}} is not a glr library (missing papers.csv or edges.csv).")
	}

	new_glr_library(
		path,
		read_table(files[["papers"]], papers_proto()),
		read_table(files[["edges"]], edges_proto())
	)
}

#' Write a library to disk
#'
#' @param lib A `glr_library`.
#'
#' @return `lib`, invisibly.
#'
#' @export
glr_write <- function(lib){
	write_table(lib$papers, file.path(lib$path, "papers.csv"))
	write_table(lib$edges, file.path(lib$path, "edges.csv"))
	invisible(lib)
}

#' @export
print.glr_library <- function(x, ...){
	cli::cli_text("<glr_library> {.path {x$path}}")
	cli::cli_text("{sum(x$papers$in_library)} paper{?s} in library, {nrow(x$papers)} total, {nrow(x$edges)} citation{?s}")
	invisible(x)
}

new_glr_library <- function(path, papers, edges){
	setkeyv(papers, "id")
	setkeyv(edges, c("from", "to"))
	structure(
		list(
			path = normalizePath(path),
			papers = papers,
			edges = edges
		),
		class = "glr_library"
	)
}

# Prototypes define the on-disk schema. They are functions, not package-level
# constatns, because data.table modifies in place and would mutate a shared one.
papers_proto <- function(){
	data.table::data.table(
		id = character(),
		doi = character(),
		title = character(),
		authors = character(),
		year = character(),
		in_library = logical(),
		download_status = character(),
		print_status = character(),
		read_status = character(),
		priority = integer(),
		tags = character(),
		added = as.IDate(character())
	)
}

edges_proto <- function(){
	data.table(
		from = character(),
		to = character()
	)
}

read_table <- function(file, proto){
	types <- vapply(
		X = proto,
		FUN = function(x){
			class(x)[1L]
		},
		FUN.VALUE = character(1L)
	)
	dates <- names(types)[types == "IDate"]
	types[dates] <- "character"
	dt <- data.table::fread(file, colClasses = types, encoding = "UTF-8")

	if(!setequal(names(dt), names(proto))){
		cli::cli_abort("{.path {file}} does not have the expected columns.")
	}

	for(j in dates){
		data.table::set(
			x = dt,
			j = j,
			value = as.IDate(dt[[j]])
		)
	}

	data.table::setcolorder(dt, names(proto))
	return(dt)
}

# Write to a temp file then rename
write_table <- function(dt, file){
	tmp <- paste0(file, ".tmp")
	data.table::fwrite(x = dt, file = tmp)
	file.rename(tmp, file)
}
