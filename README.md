# igvShinyChat

Natural-language navigation for [igvShiny](https://github.com/gladkia/igvShiny)
genome browsers. A chat panel for your Shiny app turns plain-language requests —
"go to BRCA1", "zoom out 2x", "load the variants from this URL" — into validated
igvShiny calls. Works with any model [ellmer](https://ellmer.tidyverse.org/) can
reach, including a local one, so what you type can stay on your machine.

The model proposes JSON actions; R parses, validates them against the real
browser state (and your own words), computes all zoom/pan coordinates itself,
and only then calls igvShiny. Invented track names and URLs are rejected.

![The chat moves an igvShiny browser, loads a track, asks back about an unknown one](dev/film/demo.gif)

*Live answers from Qwen4-35B running on a laptop; playback at 2x speed.*

<details>
<summary>Watch the full demo (87 s)</summary>

https://github.com/user-attachments/assets/66d6d7b2-fb5b-4a55-9589-3ba82472ddf5

</details>

## Install

```r
# igvShiny comes from Bioconductor devel (>= 1.11.5)
if (!requireNamespace("BiocManager", quietly = TRUE))
    install.packages("BiocManager")
BiocManager::install(version = "devel")
BiocManager::install("igvShiny")

# then igvShinyChat from GitHub
remotes::install_github("gladkia/igvShinyChat", build_vignettes = TRUE)
```

## Minimal app

```r
library(shiny)
library(igvShiny)
library(igvShinyChat)

ui <- bslib::page_fluid(  # shinychat needs Bootstrap 5
    fluidRow(
        column(8, igvShinyOutput("igv", height = "600px")),
        column(4, igvChatUI("nav"))
    )
)

server <- function(input, output, session) {
    output$igv <- renderIgvShiny({
        igvShiny(parseAndValidateGenomeSpec(
            genomeName = "hg38",
            initialLocus = "chr17:43,044,295-43,125,364"
        ))
    })
    # any ellmer chat; a local OpenAI-compatible server here (no key needed)
    chat <- ellmer::chat_openai_compatible(
        base_url = Sys.getenv("LLM_BASE_URL"),  # e.g. http://127.0.0.1:8081/v1
        model = Sys.getenv("LLM_MODEL"),
        credentials = function() Sys.getenv("LLM_API_KEY", "none")
    )
    igvChatServer("nav", igvId = "igv", chat = chat, genome = "hg38")
}

shinyApp(ui, server)
```

A fuller example (with a track catalogue) ships in
[`inst/examples/app.R`](inst/examples/app.R).

## Documentation

See `vignette("igvShinyChat")` for choosing a model (local first, hosted second),
what the chat can and cannot do, and exactly what is sent to the model.

## AI use

Assisted-by: Qwen (Alibaba) and Claude Code (Anthropic). Much of the code, tests
and documentation was written with these tools under the maintainers' direction.
AI tools were also used for code review. The maintainers take full responsibility
for the code and its maintenance. No third-party code is included.

## License

MIT
