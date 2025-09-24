# app.R
# Run with: shiny::runApp()

rm(list = ls())

pacman::p_load(shiny, leaflet, readxl, geosphere, bslib)

# Load towns from your XLSX (expects: region, admin_area, town, lat, lon)
nz_towns <- read_xlsx("nz_localities_with_coords_all_regions.xlsx")
nz_towns <- nz_towns[complete.cases(nz_towns$town, nz_towns$lat, nz_towns$lon), ]

pick_town_index <- function() sample.int(nrow(nz_towns), 1)

closest_other_town <- function(df, idx) {
  target <- df[idx, ]
  others <- df[-idx, , drop = FALSE]
  dists <- geosphere::distHaversine(
    p1 = cbind(others$lon, others$lat),
    p2 = c(target$lon, target$lat)
  )
  j <- which.min(dists)
  list(
    town   = others$town[j],
    region = if ("region" %in% names(df)) others$region[j] else NA_character_,
    km     = round(dists[j] / 1000, 1)
  )
}

ui <- page_navbar(
  title = "NZ Town Guessing Game",
  theme = bs_theme(
    version = 5,
    bootswatch = "minty",         # try "flatly" or "cosmo" if you prefer
    base_font = font_google("Inter"),
    heading_font = font_google("Poppins")
  ),
  nav_panel(
    "Play",
    layout_sidebar(
      sidebar = sidebar(
        width = 380,
        h4("Your Guess"),
        div(class = "coords-box mb-3",
            tags$small("Target coordinates"),
            verbatimTextOutput("coords", placeholder = TRUE)
        ),
        selectInput(
          "guess",
          "Which town is this point?",
          choices = sample(unique(nz_towns$town)),
          selected = NULL
        ),
        layout_columns(
          col_widths = c(4,4,4),
          actionButton("submit", "Submit", class = "btn-primary w-100"),
          actionButton("hint",   "Hint",   class = "btn-outline-primary w-100"),
          actionButton("giveup", "I give up", class = "btn-outline-secondary w-100")
        ),
        br(),
        # --- Replaced callout() with cards ---
        card(
          card_header("Hint"),
          p(textOutput("hint_text"), class = "mb-0")
        ),
        card(
          card_header("Feedback"),
          p(textOutput("feedback"), class = "mb-0")
        ),
        card(
          card_header("Points"),
          h2(textOutput("points_text"), class = "m-0 fw-bold")
        )
      ),
      # Main area
      card(
        full_screen = TRUE,
        card_header("Map"),
        div(style = "height: 70vh;",
            leafletOutput("map", height = "100%")
        )
      )
    )
  ),
  nav_spacer(),
  nav_item(
    tags$a(
      href = "https://www.doc.govt.nz/nature/native-animals/birds/birds-a-z/moa/",
      target = "_blank",
      class = "nav-link",
      "About moa"
    )
  ),
  # A touch of custom CSS for polish
  tags$style(HTML("
    .coords-box { background: var(--bs-light); border-radius: 0.75rem; padding: 0.5rem 0.75rem; }
    .coords-box pre { margin: 0; font-family: ui-monospace, SFMono-Regular, Menlo, monospace; }
    .card-header { font-weight: 600; }
  "))
)

server <- function(input, output, session) {
  rv <- reactiveValues(
    idx = pick_town_index(),
    round = 1,
    revealed = FALSE,
    hint_msg = "",
    points = 0
  )
  
  output$map <- renderLeaflet({
    leaflet(options = leafletOptions(minZoom = 4, maxZoom = 12)) |>
      addProviderTiles(providers$CartoDB.PositronNoLabels) |>
      setView(lng = 173, lat = -41, zoom = 5)
  })
  
  draw_point <- function() {
    town <- nz_towns[rv$idx, ]
    leafletProxy("map") |>
      clearMarkers() |>
      setView(lng = town$lon, lat = town$lat, zoom = 6) |>
      addCircleMarkers(
        lng = town$lon, lat = town$lat,
        radius = 10, color = "#d9534f", fill = TRUE, fillOpacity = 0.95,
        label = "Guess this town"
      )
  }
  
  output$coords <- renderText({
    town <- nz_towns[rv$idx, ]
    sprintf("lat = %.4f,  lon = %.4f", town$lat, town$lon)
  })
  
  output$feedback    <- renderText({ if (rv$revealed) paste0("Answer: ", nz_towns$town[rv$idx]) else "" })
  output$hint_text   <- renderText({ rv$hint_msg })
  output$points_text <- renderText({ rv$points })
  
  observeEvent(rv$round, {
    rv$revealed <- FALSE
    rv$hint_msg <- ""
    updateSelectInput(
      session, "guess",
      choices = sample(unique(nz_towns$town)),
      selected = character(0)
    )
    draw_point()
  }, ignoreInit = FALSE)
  
  observeEvent(input$submit, {
    req(input$guess)
    correct_town <- nz_towns$town[rv$idx]
    if (identical(input$guess, correct_town)) {
      rv$points <- rv$points + 1
      showModal(modalDialog(
        title = "Correct!",
        paste("Nice! The town was", correct_town, ". Starting a new round..."),
        easyClose = TRUE,
        footer = NULL
      ))
      rv$idx <- pick_town_index()
      rv$round <- rv$round + 1
    } else {
      rv$points <- 0
      showNotification("Try again (points reset to 0)", type = "error", duration = 2)
    }
  })
  
  observeEvent(input$hint, {
    hint <- closest_other_town(nz_towns, rv$idx)
    if (is.na(hint$region)) {
      rv$hint_msg <- sprintf("Closest town: %s — about %.1f km away.", hint$town, hint$km)
    } else {
      rv$hint_msg <- sprintf("Closest town: %s (%s) — about %.1f km away.", hint$town, hint$region, hint$km)
    }
  })
  
  observeEvent(input$giveup, { rv$revealed <- TRUE })
}

shinyApp(ui, server)
