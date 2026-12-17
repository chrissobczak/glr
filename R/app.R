#' Explore your library in a Shiny app
#'
#' Filter by tags and choose how many sources and leading papers to show.
#' Click a node to see the paper's details below the controls; double-click it
#' to open its PDF in a new tab, or its DOI if there is no PDF.
#'
#' @param lib A `glr_library`.
#'
#' @export
glr_app <- function(lib){
        rlang::check_installed("shiny", reason = "to run glr_app().")

        # Serve the library's pdfs/ and notes/ at <app>/pdfs/ and <app>/notes/
        shiny::addResourcePath(prefix = "pdfs", directoryPath = file.path(lib$path, "pdfs"))
        shiny::addResourcePath(prefix = "notes", directoryPath = file.path(lib$path, "notes"))

	# Should style it a tiny bit more - maybe the pdf, doi and openalex links
	# more separate, maybe vertically listed ...
	# ability to select a sinlge paper? or maybe mutli select single papers by key
	# and their neighbors ...
	# Add "date of oldest" - like filter leading papers for newest
        ui <- shiny::fluidPage(
                shiny::fluidRow(
                        shiny::column(
                                width = 3,
                                style = "height: 97vh; overflow-y: auto;",   # the panel scrolls, not the page
                                shiny::textInput(inputId = "tags", label = "Tags (regex)", value = ""),
                                shiny::numericInput(inputId = "n_sources", label = "Sources", min = 0, value = 50),
                                shiny::numericInput(inputId = "n_leading", label = "Leading papers", min = 0, value = 50),
                                shiny::hr(),
                                shiny::uiOutput(outputId = "paper")
                        ),
                        shiny::column(
                                width = 9,
				# Should draw a border around this plot
				# This plot is also over-representing papers citing
				# the giant papers .. maybe should normalize somehow?
				# what are the main objectives when using this plot...
				# finding leading edge papers with methods I want
				# What arrangement would help find those the easiest?
                                visNetwork::visNetworkOutput(outputId = "graph", height = "95vh")
                        )
                )
        )

        server <- function(input, output, session){
                # Recomputed only when an input changes; shared by the graph and the panel
                data <- shiny::reactive({
                        view_data(
                                lib = lib,
                                tags = if(nzchar(input$tags)) input$tags,
                                n_sources = input$n_sources,
                                n_leading = input$n_leading,
                                pdf_base = "pdfs/"
                        )
                })

                output$graph <- visNetwork::renderVisNetwork({
                        visNetwork::visEvents(
                                graph = view_widget(data()),
                                # Tell Shiny which node is selected, for the paper panel
                                selectNode = "function(p){ Shiny.setInputValue('selected', p.nodes[0]); }",
                                deselectNode = "function(p){ Shiny.setInputValue('selected', null); }"
                        )
                })

                output$paper <- shiny::renderUI({
                        vertices <- data()$vertices
                        i <- chmatch(input$selected %||% NA_character_, vertices$id)
                        if(is.na(i)){
                                return(shiny::helpText("Click a paper to see its details."))
                        }
                        paper_panel(vertices[i], notes_dir = file.path(lib$path, "notes"))
                })
        }

        shiny::shinyApp(ui = ui, server = server)
}

# The app's paper panel for one vertex row. Shiny escapes the text, so titles
# containing < or & display correctly.
paper_panel <- function(p, notes_dir){
        tags <- shiny::tags
        link <- function(href, text){
                tags$a(href = href, target = "_blank", text)
        }
        line <- function(label, value){
                if(is.null(value) || is.na(value) || !nzchar(value)) return(NULL)
                tags$p(tags$b(paste0(label, ": ")), value)
        }
        kind <- c(library = "In your library", source = "Source: cited by your library", leading = "Leading: cites your library")
        has_notes <- p$kind == "library" && file.exists(file.path(notes_dir, paste0(p$id, ".md")))

        shiny::tagList(
                tags$h4(p$title),
                tags$p(gsub("; ", ", ", p$authors)),
                tags$p(tags$em(paste(p$year, "\n", kind[[p$kind]]))),
                if(p$kind == "library") shiny::tagList(
                        line("Key", p$id),
                        line("Read", p$read_status),
                        line("Print", p$print_status),
                        line("Priority", as.character(p$priority)),
                        line("Tags", p$tags)
                ),
                line("Cited by (OpenAlex)", as.character(p$cited_by)),
                line("Links in this graph", as.character(p$degree)),
                tags$p(
                        if(isTRUE(p$has_pdf)) shiny::tagList(link(paste0("pdfs/", p$id, ".pdf"), "PDF"), "\n\n"),
			if(p$kind == "library" && !isTRUE(p$has_pdf)) shiny::tagList(tags$span(style = "color: grey;", "no PDF"), "\n\n"),
                        if(has_notes) shiny::tagList(link(paste0("notes/", p$id, ".md"), "Notes"), "\n\n"),
                        if(!is.na(p$doi)) shiny::tagList(link(paste0("https://doi.org/", p$doi), paste0("doi:", p$doi)), "\n\n"),
                        if(is.na(p$doi) && !is.na(p$url)) shiny::tagList(link(p$url, "Link"), "\n\n"),
                        if(!is.na(p$openalex)) link(paste0("https://openalex.org/", p$openalex), "OpenAlex")
                )
        )
}
