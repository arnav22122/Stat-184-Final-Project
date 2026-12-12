# STAT 184 Final Project
# Step 5 tests: run the app's server code with typed-in inputs
#
# Uses shiny::testServer(), which runs the real server from app.R without
# opening a browser. Each case sets the inputs, then compares what the
# customer would see against the expected message written below BEFORE
# running.
# How to run: same folder as app.R, set working directory there, click Source.

library(shiny)
source("app.R")   # loads ui, server, and (through it) 04_recommend.R

expected_bad_budget <- "Enter your budget in dollars, numbers only (for example 200000). No $ or commas."
expected_not_pos    <- "Budget must be more than $0."
# No-match messages name the blocking limit. The app's default is 2+ bedrooms,
# so the $20,000 case must name that limit (cheapest 2+ bedroom home: $40,000).
expected_20k_2beds <- "No homes match within $20,000. The cheapest home with 2 or more bedrooms is $40,000. Try a higher budget."
expected_50k_5beds <- "No homes match within $50,000. The cheapest home with 5 or more bedrooms is $90,000. Try a higher budget."
expected_none_ever <- "No homes with 4 or more bedrooms in Blmngtn at any price. Try fewer limits."
expected_20k_none  <- "No homes match within $20,000. The cheapest home in the data is $35,000. Try a higher budget."
expected_no_weights <- "Set at least one preference above 0."

passed <- 0
failed <- 0

check <- function(name, got, want) {
  if (identical(got, want)) {
    cat("PASS:", name, "\n")
    passed <<- passed + 1
  } else {
    cat("FAIL:", name, "\n   got: ", got, "\n   want:", want, "\n")
    failed <<- failed + 1
  }
}

testServer(server, {

  # Sets every input, starting from the app's defaults
  set_all <- function(budget = 200000, beds = 2, baths = 1, hoods = NULL,
                      hide_flagged = FALSE, w_size = 3, w_quality = 3,
                      w_newness = 3, w_value = 3, show_reasons = FALSE) {
    session$setInputs(budget = budget, beds = beds, baths = baths,
                      hoods = hoods, hide_flagged = hide_flagged,
                      show_reasons = show_reasons,
                      w_size = w_size, w_quality = w_quality,
                      w_newness = w_newness, w_value = w_value)
  }

  # 1. Blank box, text, or "$200,000" all arrive as NA
  set_all(budget = NA)
  check("blank or text budget (NA)", output$msg, expected_bad_budget)
  check("no table for NA budget", is.null(output$results) || output$results == "", TRUE)

  # 2. Zero and negative
  set_all(budget = 0)
  check("budget 0", output$msg, expected_not_pos)
  set_all(budget = -5)
  check("budget -5", output$msg, expected_not_pos)

  # 3. Below the cheapest home that meets the other limits
  set_all(budget = 20000)
  check("budget 20000, 2+ beds (app default)", output$msg, expected_20k_2beds)
  set_all(budget = 20000, beds = 0)
  check("budget 20000, no bed limit", output$msg, expected_20k_none)

  # 4. The bedroom limit is what blocks results, and the message must say so
  set_all(budget = 50000, beds = 5)
  check("5+ beds under 50000", output$msg, expected_50k_5beds)

  # 4b. Limits nobody meets at any price (Blmngtn has no home above 2 bedrooms)
  set_all(budget = 999999999, beds = 4, hoods = "Blmngtn")
  check("4+ beds in Blmngtn, any price", output$msg, expected_none_ever)

  # 5. All weights zero
  set_all(w_size = 0, w_quality = 0, w_newness = 0, w_value = 0)
  check("all weights 0", output$msg, expected_no_weights)

  # 6. Decimal and huge budgets work
  set_all(budget = 200000.50)
  check("budget with cents", output$msg, "Showing the top 10 homes in all neighborhoods.")
  set_all(budget = 999999999)
  check("huge budget", output$msg, "Showing the top 10 homes in all neighborhoods.")

  # 7. No neighborhood picked = all, with a note
  set_all(hoods = NULL)
  check("no neighborhood note", output$msg, "Showing the top 10 homes in all neighborhoods.")
  set_all(hoods = "CollgCr")
  check("one neighborhood only", unique(res()$neighborhood), "CollgCr")

  # 8. The app gives the same homes as calling recommend() directly
  set_all(budget = 150000, beds = 3)
  direct <- recommend(budget = 150000, min_beds = 3, min_baths = 1)
  check("app matches recommend() (test 1 search)", res()$PID, direct$PID)

  # 9. Table layout: no PID column, short notes, full reasons on request.
  # The $150k, 3-bed search includes the Edwards townhouses (1 red flag each).
  set_all(budget = 150000, beds = 3)
  check("table has no PID column", grepl("PID", output$results), FALSE)
  check("short note shown", grepl("Low price: 1 red flag", output$results), TRUE)
  check("full reasons hidden by default", is.null(output$reasons) || output$reasons == "", TRUE)
  set_all(budget = 150000, beds = 3, show_reasons = TRUE)
  check("full reasons shown when ticked",
        grepl("damage or functional issues", output$reasons), TRUE)
})

cat("\n", passed, "passed,", failed, "failed\n")
