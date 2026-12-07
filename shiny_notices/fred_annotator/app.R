# Notice-only app deployed to forrt-replications.shinyapps.io/fred_annotator,
# replacing the retired Shiny FReD Annotator (removed from the package in v0.2.0).
# Deployed by .github/workflows/deploy-shiny-notices.yml.

library(shiny)

atlas_url <- "https://forrt.org/flora-replication-atlas/"
annotator_url <- "https://forrt.org/fred-apps/annotator/"

ui <- fluidPage(
  title = "FReD Annotator has moved",
  tags$head(tags$style(HTML("
    body { font-family: system-ui, -apple-system, 'Segoe UI', sans-serif; background: #f6f6f6; color: #1a1a1a; }
    .notice { max-width: 640px; margin: 10vh auto; background: #fff; padding: 32px 36px;
              border-radius: 8px; border-top: 6px solid #fc2d2d; box-shadow: 0 2px 8px rgba(0,0,0,.08); }
    .notice h1 { font-size: 26px; margin-top: 0; }
    .notice p { font-size: 17px; line-height: 1.55; }
    .notice .btn-primary { background: #fc2d2d; border-color: #fc2d2d; margin: 4px 8px 4px 0; }
  "))),
  div(
    class = "notice",
    h1("The Shiny FReD Annotator has been superseded"),
    p(
      "Please use the ", a("FLoRA Replication Atlas", href = atlas_url),
      " to find replications of the studies in a reference list. ",
      "It is now the main interface for this."
    ),
    p(
      "The web-based ", a("FReD Annotator", href = annotator_url),
      " still works and uses the same dataset, but it will not be maintained in the future."
    ),
    a("Open the Replication Atlas", href = atlas_url, class = "btn btn-primary btn-lg"),
    a("Open the FReD Annotator", href = annotator_url, class = "btn btn-default btn-lg")
  )
)

server <- function(input, output, session) {}

shinyApp(ui, server)
