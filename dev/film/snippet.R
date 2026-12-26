library(shiny); library(igvShiny); library(igvShinyChat)

ui <- bslib::page_fluid(igvShinyOutput("igv"), igvChatUI("nav"))

server <- function(input, output, session) {
    output$igv <- renderIgvShiny(
        igvShiny(parseAndValidateGenomeSpec("hg38", "TP53")))
    chat <- ellmer::chat_openai_compatible(   # or any other ellmer chat
        base_url = "http://127.0.0.1:8096/v1", model = "qwen4",
        credentials = function() "none")
    igvChatServer("nav", igvId = "igv", chat = chat, genome = "hg38")
}

shinyApp(ui, server)

# github.com/gladkia/igvShinyChat
