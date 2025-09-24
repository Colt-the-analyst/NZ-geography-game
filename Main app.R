# app.R
# Run with: shiny::runApp()  (after installing shiny and leaflet)

pacman::p_load(shiny, leaflet, tidyverse)

# --- A small built-in dataset of NZ towns (lat, lon) ---
nz_towns <- data.frame(
  town = c(
    "Auckland","Wellington","Christchurch","Dunedin","Hamilton","Tauranga",
    "Napier","Hastings","Palmerston North","Nelson","Rotorua","New Plymouth",
    "Whanganui","Gisborne","Invercargill","Whangarei","Blenheim","Timaru",
    "Queenstown","Greymouth"
  ),
  lat = c(
    -36.8485, -41.2866, -43.5321, -45.8788, -37.7870, -37.6878,
    -39.4928, -39.6381, -40.3523, -41.2706, -38.1368, -39.0556,
    -39.9326, -38.6623, -46.4132, -35.7251, -41.5134, -44.3969,
    -45.0312, -42.4500
  ),
  lon = c(
    174.7633, 174.7756, 172.6362, 170.5028, 175.2793, 176.1651,
    176.9120, 176.8490, 175.6082, 173.2839, 176.2497, 174.0752,
    175.0500, 178.0176, 168.3538, 174.3237, 173.9612, 171.2536,
    168.6626, 171.2100
  ),
  stringsAsFactors = FALSE
)

# Helper to pick a new random town index
pick_town_index <- function() sample.int(nrow(nz_towns), 1)

ui <- fluidPage(
  titlePanel("NZ Town Guessing Game (Moa Hunt-inspired)"),
  fluidRow(
    column(
      width = 8,
      leafletOutput("map", height = 600)
    ),
    column(
      width = 4,
      tags$h4("Guess the town"),
      verbatimTextOutput("coords"),
      selectInput(
        "guess",
        "Which town is this point?",
        choices = sample(nz_towns$town),     # shuffled list initially
        selected = NULL
      ),
      actionButton("submit", "Submit guess", class = "btn-primary"),
      br(), br(),
      textOutput("feedback"),
      br(),
      actionButton("giveup", "I give up (show answer)", class = "btn-secondary")
    )
  ),
  tags$hr(),
  tags$p(
    "How it works: A red point marks a town in New Zealand. Use the coordinates shown ",
    "to pick the correct town from the dropdown. If correct, a new round begins automatically."
  )
)

server <- function(input, output, session) {
  rv <- reactiveValues(
    idx = pick_town_index(),  # current town index
    round = 1,
    revealed = FALSE
  )
  
  # Initialize the map centered on NZ
  output$map <- renderLeaflet({
    leaflet(options = leafletOptions(minZoom = 4, maxZoom = 12)) |>
      addProviderTiles(providers$CartoDB.PositronNoLabels) |>   # <- label-free
      setView(lng = 173, lat = -41, zoom = 5)
  })
  
  # Function to (re)draw the current point
  draw_point <- function() {
    town <- nz_towns[rv$idx, ]
    leafletProxy("map") |>
      clearMarkers() |>
      setView(lng = town$lon, lat = town$lat, zoom = 6) |>
      addCircleMarkers(
        lng = town$lon, lat = town$lat,
        radius = 8, color = "red", fill = TRUE, fillOpacity = 0.9,
        label = "Guess this town",
        layerId = "target"
      )
  }
  
  # Show current coordinates
  output$coords <- renderText({
    town <- nz_towns[rv$idx, ]
    sprintf("Coordinates:  lat = %.4f,  lon = %.4f", town$lat, town$lon)
  })
  
  # Feedback text
  output$feedback <- renderText({
    if (rv$revealed) {
      paste0("Answer: ", nz_towns$town[rv$idx])
    } else {
      ""
    }
  })
  
  # When the app starts or a new round begins, draw the point and (re)shuffle choices
  observeEvent(rv$round, {
    rv$revealed <- FALSE
    updateSelectInput(
      session, "guess",
      choices = sample(nz_towns$town), selected = character(0)
    )
    draw_point()
  }, ignoreInit = FALSE)
  
  # Submit guess logic
  observeEvent(input$submit, {
    req(input$guess)
    correct_town <- nz_towns$town[rv$idx]
    if (identical(input$guess, correct_town)) {
      showModal(modalDialog(
        title = "Correct!",
        paste("Nice! The town was", correct_town, ". Starting a new round..."),
        easyClose = TRUE,
        footer = NULL
      ))
      # Start a new round: pick new town, increment round
      rv$idx <- pick_town_index()
      rv$round <- rv$round + 1
    } else {
      showNotification("Try again", type = "error", duration = 2)
    }
  })
  
  # Give up button shows the answer (does not advance the round)
  observeEvent(input$giveup, {
    rv$revealed <- TRUE
  })
}

shinyApp(ui, server)
