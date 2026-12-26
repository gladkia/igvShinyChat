# Demo app for the film: an hg38 igvShiny browser and the chat, answered by a
# real model (LLM_BASE_URL, LLM_MODEL). No scripted answers.
library(shiny)
library(igvShiny)
library(igvShinyChat)

tracks <- data.frame(
    name = "NA19240",
    type = "alignment",
    url = paste0("https://raw.githubusercontent.com/igvteam/igv-data/refs/heads/",
        "main/data/tutorials/svs/NA19240.bam")
)

ui <- bslib::page_fillable(  # shinychat needs Bootstrap 5
    padding = c(16, 16, 96, 16),  # the film's caption bar sits at the bottom
    bslib::layout_columns(
        col_widths = c(8, 4),
        igvShinyOutput("igv", height = "600px"),
        igvChatUI("nav")
    )
)

server <- function(input, output, session) {
    output$igv <- renderIgvShiny({
        igvShiny(parseAndValidateGenomeSpec(genomeName = "hg38",
            initialLocus = "chr17:43,044,295-43,125,364"))
    })
    chat <- ellmer::chat_openai_compatible(
        base_url = Sys.getenv("LLM_BASE_URL"),
        model = Sys.getenv("LLM_MODEL"),
        params = ellmer::params(temperature = 0),
        credentials = function() Sys.getenv("LLM_API_KEY", "none")
    )
    igvChatServer("nav", igvId = "igv", chat = chat, tracks = tracks, genome = "hg38")
}

shinyApp(ui, server)
