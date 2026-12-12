# STAT 184 Final Project
# Step 5: Shiny app
#
# How to run: open this file in RStudio and click "Run App". It must be in
# the same folder as 04_recommend.R and ames_scored.csv.
#
# All scoring, filtering and input checks come from 04_recommend.R, the
# same file 04_tests.R tests. This file only builds the page and calls
# recommend().

library(shiny)
library(ggplot2)
library(bslib)   # page theme; installed with shiny

source("04_recommend.R")

hood_choices <- sort(unique(ames$Neighborhood))

# Short version of a note for the table, so long red-flag lists do not
# stretch the rows. Display only: recommend() still returns the full note.
short_note <- function(note) {
  n_flags <- lengths(regmatches(note, gregexpr(";", note))) + 1
  out <- note
  out[note == "Priced below similar homes"] <- "Below similar homes"
  low <- startsWith(note, "Priced low, but:")
  out[low] <- paste0("Low price: ", n_flags[low], " red flag",
                     ifelse(n_flags[low] > 1, "s", ""))
  out[note == "Unusual price, check the listing"] <- "Check listing"
  out
}


# ---- Page layout ------------------------------------------------------------

ui <- fluidPage(
  theme = bs_theme(bootswatch = "flatly"),
  # Keep each table row on one line. If the window is too narrow, the table
  # scrolls sideways instead of stretching every row tall.
  tags$style(HTML("
    #results, #reasons { overflow-x: auto; }
    #results table { white-space: nowrap; font-size: 90%; }
  ")),
  # Colored header band (colors come from the theme)
  div(class = "bg-primary text-white p-3 mb-3",
      h2("Ames Home Finder", style = "margin-top: 0;"),
      p("Set your budget and limits on the left, then say what matters most.",
        "The table and chart update as you go.", style = "margin-bottom: 0;")),
  tags$head(tags$title("Ames Home Finder")),

  sidebarLayout(
    sidebarPanel(
      width = 3,
      numericInput("budget", "Budget (dollars, numbers only)",
                   value = 200000, min = 0, step = 5000),
      sliderInput("beds", "Minimum bedrooms", min = 0, max = 6, value = 2),
      sliderInput("baths", "Minimum bathrooms", min = 1, max = 5,
                  value = 1, step = 0.5),
      selectizeInput("hoods", "Neighborhoods (leave empty for all)",
                     choices = hood_choices, multiple = TRUE),
      checkboxInput("hide_flagged", "Hide homes with red flags", value = FALSE),

      h5("How much do you care about..."),
      sliderInput("w_size", "Size", min = 0, max = 5, value = 3),
      sliderInput("w_quality", "Quality", min = 0, max = 5, value = 3),
      sliderInput("w_newness", "Newer home", min = 0, max = 5, value = 3),
      sliderInput("w_value", "Priced below similar homes", min = 0, max = 5, value = 3)
    ),

    mainPanel(
      width = 9,
      textOutput("msg"),
      tableOutput("results"),
      checkboxInput("show_reasons", "Show red-flag reasons", value = FALSE),
      tableOutput("reasons"),
      plotOutput("plot", height = "350px"),
      p(em("Notes: 'Priced below similar homes' means the home sold for 10 to 25%
            less than the model expects, with no red flags. These are past
            sales from 2006 to 2010."))
    )
  )
)


# ---- Server -----------------------------------------------------------------

server <- function(input, output, session) {

  # Either a data frame of homes or a message for the customer
  res <- reactive({
    recommend(budget = input$budget,
              min_beds = input$beds,
              min_baths = input$baths,
              neighborhoods = input$hoods,
              hide_flagged = input$hide_flagged,
              w_size = input$w_size,
              w_quality = input$w_quality,
              w_newness = input$w_newness,
              w_value = input$w_value)
  })

  output$msg <- renderText({
    r <- res()
    if (is.character(r)) return(r)
    if (length(input$hoods) == 0) {
      return(paste("Showing the top", nrow(r), "homes in all neighborhoods."))
    }
    paste("Showing the top", nrow(r), "homes.")
  })

  output$results <- renderTable({
    r <- res()
    if (is.character(r)) return(NULL)
    # Note goes right after Price so it stays visible in a narrow window;
    # the less important columns are the ones that scroll off.
    data.frame(Rank = 1:nrow(r),
               Neighborhood = r$neighborhood,
               Price = scales::dollar(r$price),
               Note = short_note(r$note),
               "Sq ft" = r$sqft,
               Beds = r$beds,
               Baths = r$baths,
               Quality = r$quality,
               Age = r$age,
               Score = r$score,
               check.names = FALSE)
  }, digits = 1)

  # Full reasons for flagged homes, only when the box is ticked
  output$reasons <- renderTable({
    r <- res()
    if (is.character(r) || !input$show_reasons) return(NULL)
    flagged <- startsWith(r$note, "Priced low, but:")
    if (!any(flagged)) return(data.frame(Reasons = "No homes in this list have red flags."))
    data.frame(Rank = which(flagged),
               Neighborhood = r$neighborhood[flagged],
               Reasons = sub("Priced low, but: ", "", r$note[flagged]))
  })

  output$plot <- renderPlot({
    r <- res()
    if (is.character(r)) return(NULL)
    in_budget <- ames[ames$price <= input$budget, ]

    # One color per kind of note, so good deals and problem homes stand apart
    r$rank <- 1:nrow(r)
    r$kind <- "No note"
    r$kind[r$note == "Priced below similar homes"] <- "Below similar homes"
    r$kind[startsWith(r$note, "Priced low, but:")] <- "Low price, red flags"
    r$kind[r$note == "Unusual price, check the listing"] <- "Check listing"
    note_colors <- c("Below similar homes" = "#18BC9C",
                     "Low price, red flags" = "#E67E22",
                     "Check listing" = "#8E44AD",
                     "No note" = "#2C3E50")

    ggplot() +
      geom_point(data = in_budget, aes(x = area, y = price),
                 color = "grey85", size = 1.5) +
      geom_point(data = r, aes(x = sqft, y = price, color = kind), size = 7) +
      geom_text(data = r, aes(x = sqft, y = price, label = rank),
                color = "white", size = 3.5, fontface = "bold") +
      scale_color_manual(values = note_colors, name = NULL) +
      scale_y_continuous(labels = scales::dollar) +
      scale_x_continuous(labels = scales::comma) +
      labs(title = "Your top 10 homes among everything in your budget",
           subtitle = "Numbers match the Rank column. Grey dots are all other homes in budget.",
           x = "Living area (sq ft)", y = "Sale price") +
      theme_minimal(base_size = 14) +
      theme(legend.position = "top",
            plot.title = element_text(face = "bold"))
  })
}

shinyApp(ui, server)
