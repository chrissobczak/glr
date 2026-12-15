#' Request the bib file for a DOI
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
