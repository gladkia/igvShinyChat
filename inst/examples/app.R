# igvShinyChat example: igvShiny hg38 browser + natural-language chat panel.
#
# The chat is created from environment variables; no key lives in this file:
#   LLM_BASE_URL  e.g. http://127.0.0.1:8081/v1 (local OpenAI-compatible server)
#   LLM_MODEL     e.g. Qwen2.5-Coder-7B-Instruct
#   LLM_API_KEY   optional; local servers usually need none
#
# Run: Rscript -e 'shiny::runApp("inst/examples/app.R")'

library(shiny)
library(igvShiny)
library(igvShinyChat)

tracks <- data.frame(
    name = c("normal.bam", "variants.vcf", "genes.bed"),
    type = c("alignment", "variant", "annotation"),
    url = c("https://data.example.org/normal.bam",
        "https://data.example.org/variants.vcf",
        "https://data.example.org/genes.bed"),
    stringsAsFactors = FALSE
)

ui <- fluidPage(
    titlePanel("igvShinyChat"),
    fluidRow(
        column(8, igvShinyOutput("igv", height = "600px")),
        column(4, igvChatUI("nav"))
    )
)

server <- function(input, output, session) {
    output$igv <- renderIgvShiny({
        igvShiny(parseAndValidateGenomeSpec(
            genomeName = "hg38",
            initialLocus = "chr1:155,000,000-155,010,000"
        ))
    })
    chat <- ellmer::chat_openai_compatible(
        base_url = Sys.getenv("LLM_BASE_URL"),
        model = Sys.getenv("LLM_MODEL"),
        params = ellmer::params(temperature = 0),
        credentials = if (nzchar(Sys.getenv("LLM_API_KEY"))) {
            function() Sys.getenv("LLM_API_KEY")
        } else {
            NULL
        }
    )
    igvChatServer("nav", igvId = "igv", chat = chat, tracks = tracks, genome = "hg38")
}

shinyApp(ui = ui, server = server)