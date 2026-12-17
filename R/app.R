#' Explore your library in a Shiny app
#'
#' Filter by tags, choose how many source and leading papers to show
#' and change colors. Double-click a node to open its PDF in a new
#' tab, or its DOI if there is no PDF.
#'
#' @param lib A `glr_library`.
#'
#' @export
glr_app <- function(lib){
	rlang::check_installed("shiny", reason = "to run glr_app().")

	# Serve the library's pdfs/ folder at <app>/pdfs/ so the browser can open them
	shiny::addResourcePath(prefix = "pdfs", directoryPath = file.path(lib$path, "pdfs"))
	palette <- glr_colors()

	ui <- shiny::fluidPage(
		shiny::sidebarLayout(
			shiny::sidebarPanel(
				width = 2,
				shiny::textInput(
					inputId = "tags",
					label = "Tags (regex)",
					value = ""
				),
				shiny::numericInput(
					inputId = "n_sources",
					label = "Source papers",
					min = 0,
					value = 50
				),
				shiny::numericInput(
					inputId = "n_leading",
					label = "Leading papers",
					min = 0,
					value = 50
				)
			),
			shiny::mainPanel(
				width = 10,
				visNetwork::visNetworkOutput(outputId = "graph", height = "95vh")
			)
		)
	)

	server <- function(input, output, session){
		output$graph <- visNetwork::renderVisNetwork({
			view_widget(
				view_data(
					lib = lib,
					tags = if(nzchar(input$tags)) input$tags,
					n_sources = input$n_sources,
					n_leading = input$n_leading,
					pdf_base = "pdfs/"
				)
			)
		})
	}

	shiny::shinyApp(ui = ui, server = server)
}
