# Node colours: one per read status for library papers, one per kind for the rest
node_colors <- function(){
        c(
                unread = "#FF9C9C",
                skimmed = "#C29100",
                read = "#00BA5E",
                source = "#D9D9D9",
                leading = "#A0CBE8"
        )
}

# All vertices. Library papers have id = BibTeX key; other works keep their
# OpenAlex ID. kind is "library", "source" (cited by a library paper) or
# "leading" (cites a library paper); a work that is both counts as a source.
# Cached works linked to no library paper (e.g. after an entry is deleted) are dropped.
library_vertices <- function(lib){
        oa <- resolve_openalex(lib)
        status <- lib$status[chmatch(lib$entries$key, lib$status$key)]

        library_rows <- data.table(
                id = lib$entries$key,
                kind = "library",
                doi = lib$entries$doi,
                url = lib$entries$url,
                openalex = oa,
                title = lib$entries$title,
                authors = lib$entries$authors,
                year = lib$entries$year,
                cited_by = lib$works$cited_by[chmatch(oa, lib$works$id)],
                has_pdf = has_pdf(lib),
                read_status = status$read_status,
                print_status = status$print_status,
                priority = status$priority,
                tags = status$tags
        )

        linked <- oa[!is.na(oa)]
        others <- lib$works[!(lib$works$id %chin% linked)]
        is_source <- others$id %chin% lib$edges$to[lib$edges$from %chin% linked]
        is_leading <- others$id %chin% lib$edges$from[lib$edges$to %chin% linked]
        keep <- is_source | is_leading
        others <- others[keep]

        other_rows <- data.table(
                id = others$id,
                kind = fifelse(is_source[keep], "source", "leading"),
                doi = others$doi,
                openalex = others$id,
                title = others$title,
                authors = others$authors,
                year = others$year,
                cited_by = others$cited_by,
                has_pdf = rep(FALSE, nrow(others))
        )
        rbindlist(list(library_rows, other_rows), use.names = TRUE, fill = TRUE)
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

# Keys of library papers whose tags match the regex; all library papers when
# tags is NULL. grepl() is FALSE for papers with no tags (NA).
select_library <- function(vertices, tags = NULL){
        keep <- vertices$kind == "library"
        if(!is.null(tags)){
                keep <- keep & grepl(pattern = tags, x = vertices$tags, perl = TRUE)
                if(!any(keep)){
                        cli::cli_abort("No library papers have tags matching {.val {tags}}.")
                }
        }
        vertices$id[keep]
}

# The top n works of one kind linked to the given library papers. N is how
# many of those papers each work is linked to (its degree towards them);
# ties go to the work OpenAlex counts as more cited.
rank_works <- function(vertices, edges, library_ids, kind, n){
        candidates <- vertices[vertices$kind == kind]
        # The other end of each edge touching one of the library papers
        ends <- if(kind == "source"){
                edges$to[edges$from %chin% library_ids]
        }else{
                edges$from[edges$to %chin% library_ids]
        }
        ends <- ends[ends %chin% candidates$id]

        ranked <- candidates[chmatch(unique(ends), candidates$id)]
        set(x = ranked, j = "N", value = tabulate(chmatch(ends, ranked$id), nbins = nrow(ranked)))
        setorderv(x = ranked, cols = c("N", "cited_by"), order = c(-1L, -1L), na.last = TRUE)
        ranked[seq_len(min(n, nrow(ranked)))]
}

#' Build the citation graph
#'
#' For your own analysis with igraph, e.g. `igraph::page_rank()`.
#'
#' @param lib A `glr_library`.
#' @param sources Logical; include works cited by library papers.
#' @param leading Logical; include works that cite library papers.
#'
#' @return A directed `igraph`, edges pointing from citing paper to cited paper.
#'      Library papers are named by BibTeX key, other works by OpenAlex ID; the
#'      vertex attribute `kind` is `"library"`, `"source"` or `"leading"`.
#'
#' @export
glr_graph <- function(lib, sources = TRUE, leading = TRUE){
        vertices <- library_vertices(lib)
        kinds <- c("library", if(sources) "source", if(leading) "leading")
        vertices <- vertices[vertices$kind %chin% kinds]
        igraph::graph_from_data_frame(d = library_edges(lib, vertices), directed = TRUE, vertices = vertices)
}

#' Sources: works your library cites, most cited first
#'
#' Needs [glr_sync_sources()] first.
#'
#' @param lib A `glr_library`.
#' @param n Integer; how many to return.
#' @param tags Regular expression; count only library papers whose tags match.
#'
#' @return A `data.table` with a column `N`: how many (matching) library papers
#'      cite each work. Ties are ordered by OpenAlex citation count, `cited_by`.
#'
#' @export
glr_sources <- function(lib, n = 20L, tags = NULL){
        vertices <- library_vertices(lib)
        edges <- library_edges(lib, vertices)
        rank_works(vertices, edges, select_library(vertices, tags), kind = "source", n = n)
}

#' Leading papers: works that cite your library, most connected first
#'
#' Needs [glr_sync_leading()] first.
#'
#' @inheritParams glr_sources
#'
#' @return A `data.table` with a column `N`: how many (matching) library papers
#'      each work cites. Ties are ordered by OpenAlex citation count, `cited_by`.
#'
#' @export
glr_leading <- function(lib, n = 20L, tags = NULL){
        vertices <- library_vertices(lib)
        edges <- library_edges(lib, vertices)
        rank_works(vertices, edges, select_library(vertices, tags), kind = "leading", n = n)
}

#' View the library as an interactive network
#'
#' Opens as a browser tab. Library papers are labelled by key and coloured by
#' read status; sources (works your library cites) are grey and leading papers
#' (works citing your library) are blue. Node size is degree in the shown graph.
#' Double-click a node to open its PDF, or its DOI if there is no PDF.
#'
#' @param lib A `glr_library`.
#' @param tags Regular expression (Perl syntax); show only library papers whose
#'      tags match, and their sources and leading papers. `NULL` shows all.
#' @param n_sources Integer; how many sources to show, those cited by the most
#'      shown library papers.
#' @param n_leading Integer; how many leading papers to show, those citing the
#'      most shown library papers (needs [glr_sync_leading()]).
#'
#' @return A visNetwork htmlwidget.
#'
#' @export
glr_view <- function(lib, tags = NULL, n_sources = 50L, n_leading = 50L){
        data <- view_data(
                lib = lib,
                tags = tags,
                n_sources = n_sources,
                n_leading = n_leading,
                pdf_base = paste0("file://", lib$path, "/pdfs/")
        )
        view_widget(data)
}

# Nodes and edges for visNetwork, plus the shown vertices for the app's paper
# panel. pdf_base is where the browser finds PDFs: a file:// path for
# glr_view(), the app's resource path for glr_app().
view_data <- function(lib, tags = NULL, n_sources = 50L, n_leading = 50L, pdf_base){
        vertices <- library_vertices(lib)
        all_edges <- library_edges(lib, vertices)
        library_ids <- select_library(vertices, tags)

        shown <- c(
                library_ids,
                rank_works(vertices, all_edges, library_ids, kind = "source", n = n_sources)$id,
                rank_works(vertices, all_edges, library_ids, kind = "leading", n = n_leading)$id
        )
        vertices <- vertices[vertices$id %chin% shown]
        edges <- library_edges(lib, vertices)
        set(x = edges, j = "arrows", value = "to")   # edges is a new table, the cache is untouched

        # Degree in the shown graph: how many shown papers each one is linked to
        set(
                x = vertices,
                j = "degree",
                value = tabulate(chmatch(c(edges$from, edges$to), vertices$id), nbins = nrow(vertices))
        )

        is_library <- vertices$kind == "library"
        status <- fifelse(is_library, vertices$read_status, vertices$kind)
        surname <- sub(".* ", "", sub(";.*", "", vertices$authors))
        href <- fifelse(is.na(vertices$doi), vertices$url, paste0("https://doi.org/", vertices$doi))

	# Library papers without a PDF are hollow: white inside
	status_color <- unname(node_colors()[status])
	hollow <- is_library & !vertices$has_pdf
	fill <- fifelse(hollow, "#FFFFFF", status_color)

        nodes <- data.table(
                id = vertices$id,
                label = fifelse(is_library, vertices$id, paste(surname, vertices$year)),
                title = paste0("<b>", vertices$title, "</b><br>", surname, " et al. ", vertices$year),   # hover tooltip
		color.background = fill,
		color.border = status_color,
		color.highlight.background = fill,
		color.highlight.border = status_color,
		borderWidth = fifelse(hollow, 3, 1),
                value = vertices$degree,   # visNetwork scales node size by value
                # Read by the double-click handler; "" rather than NA so JavaScript sees "nothing"
                pdf = fifelse(vertices$has_pdf, paste0(pdf_base, vertices$id, ".pdf"), ""),
                link = fifelse(is.na(href), "", href)
        )
        list(nodes = nodes, edges = edges, vertices = vertices)
}

view_widget <- function(data){
        widget <- visNetwork::visNetwork(
                nodes = data$nodes,
                edges = data$edges,
                width = "100%",
                height = "95vh"
        )
        # Positions computed once in R; a fixed seed keeps the layout the same between redraws
        widget <- visNetwork::visIgraphLayout(graph = widget, randomSeed = 1L)
        widget <- visNetwork::visOptions(graph = widget, highlightNearest = TRUE)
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
