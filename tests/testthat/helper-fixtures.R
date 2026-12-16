fake_work <- function(id, doi, refs = character()){
	list(
		id = paste0("https://openalex.org/", id),
		doi = if(!is.null(doi)) paste0("https://doi.org/", doi),
		display_name = paste("Ode to Charles the Cat", id),
		publication_year = 2000L,
		authorships = list(list(author = list(display_name = "Charles Sobczak"))),
		referenced_works = as.list(paste0("https://openalex.org/", refs))
	)
}

# W1 cites W2 and W3; W2 cites W3 and W9
fake_refs <- list(W1 = c("W2", "W3"), W2 = c("W3", "W9"))

test_bib <- c(
	"@article{Krumsiek_2011,",
	"\ttitle = {Gaussian graphical modeling},",
	"\tauthor = {Krumsiek, Jan and Suhre, Karsten},",
	"\tjournal = {BMC Systems Biology},",
	"\tyear = {2011},",
	"\tdoi = {10.1186/1752-0509-5-21}",
	"}",
	"",
	"@techreport{Gelman_1997,",
	"\ttitle = {Poststratification into many categories},",
	"\tauthor = {Gelman, Andrew and Little, Thomas C},",
	"\tinstitution = {Statistics Canada},",
	"\tyear = {1997}",
	"}",
	"",
	"@misc{Other_2000,",
	"\ttitle = {Other},",
	"\tauthor = {Byron, Ada},",
	"\tyear = {2000},",
	"\topenalex = {W1}",
	"}"
)

local_library <- function(bib = test_bib, env = parent.frame()){
	path <- tempfile("glr-")
	dir.create(path)
	writeLines(bib, file.path(path, "library.bib"))
	withr::defer(unlink(path, recursive = TRUE), envir = env)
	path
}
