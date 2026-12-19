library(shiny)
library(bslib)
library(tidyverse)
library(plotly)

ast <- read_csv("data/ast_clean.csv", show_col_types = FALSE)

ui <- page_sidebar(
  title = "Can Bacteria Become Resistant to Antibiotics?",
  sidebar = sidebar(
    selectInput("species", "Bacterial species",
                choices = sort(unique(ast$species))),
    selectInput("antibiotic", "Antibiotic",
                choices = sort(unique(ast$antibiotic_name)))
  ),
  card(
    card_header("Test results in this dataset"),
    textOutput("summary"),
    plotlyOutput("plot")
  ),
  card(
    card_header("What this does and doesn't tell you"),
    p("These are laboratory test results that researchers submitted to a
      public database. They are not a random sample of all bacteria, so
      these bars do not show how common resistance is in general."),
    p("A result here means a lab test found the bacteria susceptible or
      resistant to this antibiotic. It is not the same as detecting a
      resistance gene.")
  )
)

server <- function(input, output, session) {
  
  selected <- reactive({
    ast |>
      filter(species == input$species,
             antibiotic_name == input$antibiotic)
  })
  
  output$summary <- renderText({
    d <- selected()
    n_all <- nrow(d)
    n_missing <- sum(is.na(d$resistance_phenotype))
    paste0(format(n_all - n_missing, big.mark = ","),
           " tests with a recorded result (",
           format(n_missing, big.mark = ","),
           " tests had no result recorded and are left out).")
  })
  
  output$plot <- renderPlotly({
    d <- selected() |>
      filter(!is.na(resistance_phenotype)) |>
      count(resistance_phenotype)
    
    p <- ggplot(d, aes(x = resistance_phenotype, y = n,
                       fill = resistance_phenotype)) +
      geom_col(show.legend = FALSE) +
      labs(x = "Test result", y = "Number of tests") +
      theme_minimal()
    
    ggplotly(p)
  })
}

shinyApp(ui, server)