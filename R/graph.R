# All vertices: library papers (id = BibTeX key) and frontier papers (id = OpenAlex ID)
library_vertices <- function(lib){
	oa <- resolve_openalex(lib)
	status <- lib$status[chmatch(lib$entries$key, lib$status$key)]

	library_rows <- data.table(
		id = lib$entries$key,
		doi = lib$entries$doi,
		url = lib$entries$url,
		openalex = oa,
		title = lib$entries$title,
		authors = lib$entries$authors,
		year = lib$entries$year,
		in_library = TRUE,
		has_pdf = file.exists(file.path(lib$path, "pdfs", paste0(lib$entries$key, ".pdf"))),
		read_status = status$read_status,
		print_status = status$print_status,
		priority = status$priority,
		tags = status$tags
	)

	frontier <- lib$works[!(lib$works$id %chin% oa)]
	frontier_rows <- data.table(
		id = frontier$id,
		doi = frontier$doi,
		openalex = frontier$id,
		title = frontier$title,
		authors = frontier$authors,
		year = frontier$year,
		in_library = FALSE,
		has_pdf = FALSE
	)
	rbindlist(list(library_rows, frontier_rows), use.names = TRUE, fill = TRUE)
}

# Cached edges with library papers' OpenAlex IDs replaced by their keys,
# keeping only edges whose two ends are both in `vertices`
library_edges <- function(lib, vertices){
	oa <- resolve_openalex(lib)
	linked <- !is.na(oa)
	to_vertex_id <- function(x){
		i <- chmatch(x, oa[linked])
		fifelse(is.na(i), x, lib$entries$key[linked][i])
	}
	edges <- data.table(
		from = to_vertex_id(lib$edges$from),
		to = to_vertex_id(lib$edges$to)
	)
	edges[edges$from %chin% vertices$id & edges$to %chin% vertices$id]
}

#' Build the citation graph
#'
#' @param lib A `glr_library`.
#' @param frontier Logical; include papers not in the library.
#'
#' @return A directed `igraph`, edges pointing from citing paper to cited paper.
#'   Library papers are named by BibTeX key, frontier papers by OpenAlex ID.
#'
#' @export
glr_graph <- function(lib, frontier = TRUE){
	vertices <- library_vertices(lib)
	if(!frontier){
		vertices <- vertices[vertices$in_library]
	}
	edges <- library_edges(lib, vertices)
	igraph::graph_from_data_frame(d = edges, directed = TRUE, vertices = vertices)
}

#' Frontier papers ranked by how many library papers cite them
#'
#' @param lib A `glr_library`.
#' @param n Integer; how many to return.
#'
#' @return A `data.table` of papers with a column `N`: how many library papers cite each one.
#'
#' @export
glr_frontier <- function(lib, n = 20L){
	vertices <- library_vertices(lib)
	edges <- library_edges(lib, vertices)
	library_ids <- vertices$id[vertices$in_library]

	outward <- edges[edges$from %chin% library_ids & !(edges$to %chin% library_ids)]
	counts <- outward[, .N, by = "to"]
	setorderv(x = counts, cols = "N", order = -1L)
	counts <- counts[seq_len(min(n, nrow(counts)))]

	# Rows come out in counts order, so most cited first
	vertices[counts, on = c(id = "to")]
}

#' View the library as an interactive network
#'
#' Opens in your browser. Library papers are labelled by key and coloured by
#' read status. The `frontier_n` papers outside the library that are cited by
#' the most shown library papers are grey.
#'
#' @param lib A `glr_library`.
#' @param tags Regular expression (Perl syntax); show only library papers whose
#' 	tags match, and the frontier of those papers. `NULL` shows all. Papers
#' 	without tags never match. Use `"(?i)gwas"` to ignore case.
#' @param frontier_n Integer; how many frontier papers to show.
#'
#' @return A visNetwork htmlwidget.
#'
#' @export
glr_view <- function(lib, tags = NULL, frontier_n = 50L){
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

        # Papers outside the library, ranked by how many shown papers cite them
        all_edges <- library_edges(lib, vertices)
        out <- all_edges[all_edges$from %chin% library_ids & !(all_edges$to %chin% all_library)]
        counts <- out[, .N, by = "to"]
        setorderv(x = counts, cols = "N", order = -1L)

        shown <- c(library_ids, counts$to[seq_len(min(frontier_n, nrow(counts)))])
        vertices <- vertices[vertices$id %chin% shown]
        edges <- library_edges(lib, vertices)
        set(x = edges, j = "arrows", value = "to")   # edges is a new table, the cache is untouched

        colours <- c(
                unread = "#e15759",
                skimmed = "#f28e2b",
                read = "#59a14f",
                frontier = "#bab0ac"
        )
        status <- fifelse(vertices$in_library, vertices$read_status, "frontier")
        surname <- sub(".* ", "", sub(";.*", "", vertices$authors))

        # Tooltip link: the DOI if there is one, else the bib entry's url, else nothing
        href <- fifelse(is.na(vertices$doi), vertices$url, paste0("https://doi.org/", vertices$doi))
        link_text <- fifelse(is.na(vertices$doi), vertices$url, paste0("doi:", vertices$doi))
        link <- fifelse(
                is.na(href),
                "",
                paste0('<br><a href="', href, '" target="_blank">', link_text, '</a>')
        )

        nodes <- data.table(
                id = vertices$id,
                label = fifelse(
                        vertices$in_library,
                        vertices$id,
                        paste(surname, vertices$year)
                ),
                title = paste0("<b>", vertices$title, "</b><br>", vertices$authors, link),   # hover tooltip
                color = unname(colours[status])
        )

        # visIgraphLayout() computes positions once in R instead of a physics
        # simulation in the browser, which is much faster for large graphs
        widget <- visNetwork::visNetwork(
                nodes = nodes,
                edges = edges,
                width = "100%",
                height = "95vh"
        )
        widget <- visNetwork::visIgraphLayout(graph = widget)
        widget <- visNetwork::visOptions(graph = widget, highlightNearest = TRUE)
        visNetwork::visInteraction(graph = widget, tooltipStay = 1000)   # ms the tooltip stays after leaving the node
}
