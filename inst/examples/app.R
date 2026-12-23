# igvShinyChat example: igvShiny hg19 browser + natural-language chat panel.
#
# The chat is created from environment variables; no key lives in this file:
#   LLM_BASE_URL  e.g. http://127.0.0.1:8081/v1 (local OpenAI-compatible server)
#   LLM_MODEL     e.g. Qwen2.5-Coder-7B-Instruct
#   LLM_API_KEY   optional; local servers need none (a placeholder is sent)
#
# Run: Rscript -e 'shiny::runApp("inst/examples/app.R")'

library(shiny)
library(igvShiny)
library(igvShinyChat)

# public data the user can ask for by name ("load the 1000 Genomes sample")
tracks <- data.frame(
    name = "HG02450.bam",
    type = "alignment",
    url = paste0("https://1000genomes.s3.amazonaws.com/phase3/data/HG02450/alignment/",
        "HG02450.mapped.ILLUMINA.bwa.ACB.low_coverage.20120522.bam"),
    stringsAsFactors = FALSE
)

ui <- bslib::page_fluid(  # shinychat needs Bootstrap 5
    titlePanel("igvShinyChat"),
    fluidRow(
        column(8, igvShinyOutput("igv", height = "600px")),
        column(4, igvChatUI("nav"))
    )
)

server <- function(input, output, session) {
    output$igv <- renderIgvShiny({
        igvShiny(parseAndValidateGenomeSpec(
            genomeName = "hg19",
            initialLocus = "chr17:41,196,000-41,200,000"
        ))
    })
    chat <- ellmer::chat_openai_compatible(
        base_url = Sys.getenv("LLM_BASE_URL"),
        model = Sys.getenv("LLM_MODEL"),
        params = ellmer::params(temperature = 0),
        # local servers need no key, but ellmer requires one: send a placeholder
        credentials = function() Sys.getenv("LLM_API_KEY", "none")
    )
    igvChatServer("nav", igvId = "igv", chat = chat, tracks = tracks, genome = "hg19")
}

shinyApp(ui = ui, server = server)