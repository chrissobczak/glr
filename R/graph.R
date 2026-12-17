#' Default node colors
#'
#' @return A named character vector: one color per read status.
#'
#' @export
glr_colors <- function(){
	c(
		unread = "#FF9C9C",
		skimmed = "#C29100",
		read = "#00BA5E",
		other = "#D9D9D9"
	)
}

#' View the library as an interactive network
#'
#' Opens as a browser tab. Library papers are labelled by key and
#' colored by read status. The `n_sources` papers outside the library
#' that are cited by the most shown library papers are grey and
#' the `n_leading` new papers that cite papers in the library are grey.
#' Double-click a node to open its PDF, or its DOI if there is no PDF
#' downloaded.
#'
#' @param lib A `glr_library`.
#' @param tags Regular expression (Perl syntax); show only library papers
#' 	whose tags match, and the extended graph connected to them. `NULL`
#' 	shows all.
#' @param n_sources Integer; how many papers referenced by your library to
#' 	show (sorted by the degree of the source paper in the citation graph).
#' 	The default is 50.
#' @param n_leading Integer; how many papers citing your library to show.
#' 	(also sorted by degree). The default is 50.
#' @param colors Named character vector overriding some of [glr_colors()],
#' 	ex: `c(read = "darkgreen")`.
#'
#' @return A visNetwork htmlwidget.
#'
#' @export
glr_view <- function(
	lib,
	tags = NULL,
	n_sources = 50L,
	n_leading = 50L,
	colors = NULL
){
	view_widget(
		view_data(
			lib = lib,
			tags = tags,
			n_sources = n_sources,
			n_leading = n_leading,
			colors = colors,
			pdf_base = paste0("file://", lib$path, "/pdfs")
		)
	)
}

# Nodes and edges for visNetwork. pdf_base is where the browser finds PDFs:
# a file:// path for glr_view(), the app's resource path for glr_app().
view_data <- function(
	lib,
	tags = NULL,
	n_sources = 50L,
	n_leading = 50L,
	colors = NULL,
	pdf_base
){
	vertices <- library_vertices(lib)
	all_library <- vertices$id[vertices$in_library]

	# Library papers to show; grepl() is FALSE for papers with no tags (NA)
	keep <- vertices$in_library
	if(!is.null(tags)){
		keep <- keep & grepl(pattern = tags, x = vertices$tags, perl = TRUE)
		if(!any(keep)){
			cli::cli_abort("No library papers have tags matching {.val {tags}}.")
		}
	}
	library_ids <- vertices$id[keep]

	# Papers outside the library, ranked by degree (how many shown papers cite them)
	all_edges <- library_edges(lib, vertices)
	out <- all_edges[
		all_edges$from %chin% library_ids &
		!(all_edges$to %chin% all_library)
	]
	counts <- out[, .N, by = "to"]
	setorderv(x = counts, cols = "N", order = -1L)

	shown <- c(
		library_ids,
		counts$to[seq_len(min(n_sources, nrow(counts)))]
	)
	vertices <- vertices[vertices$id %chin% shown]
	edges <- library_edges(lib, vertices)
	set(x = edges, j = "arrows", value = "to")

	palette <- glr_colors()
	palette[names(colors)] <- colors
	status <- fifelse(vertices$in_library, vertices$read_status, "other")
	surname <- sub(".* ", "", sub(";.*", "", vertices$authors))

	# Tooltip link: the DOI if there is one, else the bib entry's url,
	# else nothing
	href <- fifelse(
		is.na(vertices$doi),
		vertices$url,
		paste0("https://doi.org/", vertices$doi)
	)
	link_text <- fifelse(
		is.na(vertices$doi),
		vertices$url,
		paste0("doi:", vertices$doi)
	)

	nodes <- data.table(
		id = vertices$id,
		label = fifelse(
			vertices$in_library,
			vertices$id,
			paste(surname, vertices$year)
		),
		title = paste0( # hover tooltip
			"<b>",
			vertices$title,
			"</b><br>",
			vertices$authors,
			fifelse(
				is.na(href),
				"",
				paste0(
					'<br><a href="',
					href,
					'" target="_blank">',
					link_text,
					'</a>'
				)
			)
		),
		color = unname(palette[status]),
		# Read by the double click handler
		pdf = fifelse(
			vertices$has_pdf,
			paste0(pdf_base, vertices$id, ".pdf"),
			"" # if no pdf, blank / empty
		),
		link = fifelse(is.na(href), "", href)
	)
	list(nodes = nodes, edges = edges)
}

view_widget <- function(data){
	widget <- visNetwork::visNetwork(
		nodes = data$nodes,
		edges = data$edges,
		width = "100%",
		height = "95vh"
	)
	# Positions computed once in R
	widget <- visNetwork::visIgraphLayout(graph = widget, randomSeed = 1L)
	widget <- visNetwork::visOptions(graph = widget, highlightNearest = TRUE)
	widget <- visNetwork::visInteraction(graph = widget, tooltipStay = 10000)
	visNetwork::visEvents(
		graph = widget,
		doubleClick = "function(p){
			if(!p.nodes.length) return;
			var node = this.body.data.nodes.get(p.nodes[0]);
			var target = node.pdf || node.link;
			if(target) window.open(target, '_blank');
		}"
	)
}
