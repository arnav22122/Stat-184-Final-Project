# STAT 184 Final Project
# Step 4: Recommender
#
# Reads ames_scored.csv (from 03_regression.R) and does not change it.
# This file only DEFINES recommend(). It prints nothing except the row
# count and runs no tests, so app.R and 04_tests.R can both load it with
# source("04_recommend.R") and use the exact same code.
#
# How a home is scored:
#   Hard limits first: price within budget, enough bedrooms and bathrooms,
#   and (optional) only the neighborhoods asked for.
#   Then four parts, each 0 to 1:
#     size    = living area, rescaled among the homes that passed the limits
#     quality = Overall.Qual, rescaled the same way
#     newness = younger is better, rescaled the same way
#     value   = how far below prediction it sold (capped at 25%), times
#               VALUE_MAX, so the most it can be worth is VALUE_MAX
#   Rescaling among the homes that passed means "best for this budget".
#   Layer 4: value only counts for homes labeled "Priced below similar
#   homes". Homes with red flags or an unusual price get value = 0.
#   Score = weighted average of the four parts, using the customer's weights.
#
# Why VALUE_MAX = 0.25: with it at 1, a full value score swamped the other
# parts and at default weights 6 to 9 of the top 10 changed just from
# turning value on. Rule set before tuning: at default weights, at least
# 5 of the top 10 must stay the same as with value off, at every test
# budget. Test 6 below checks this.

VALUE_MAX <- 0.25

ames <- read.csv("ames_scored.csv")
cat("Rows read:", nrow(ames), "\n")   # should be 2654

rescale01 <- function(x) {
  if (max(x) == min(x)) return(rep(0.5, length(x)))
  (x - min(x)) / (max(x) - min(x))
}

clean_value <- ames$value_type == "below similar homes"
ames$s_value <- ifelse(clean_value, VALUE_MAX * pmin(ames$value_gap_pct, 25) / 25, 0)


# ---- Input checks (used by both app.R and the tests) ------------------------

# Returns "" if the budget is usable, otherwise a message for the customer.
# A blank box, text, or "$200,000" all reach R as NA from a number box.
check_budget <- function(budget) {
  if (length(budget) == 0 || is.na(budget)) {
    return("Enter your budget in dollars, numbers only (for example 200000). No $ or commas.")
  }
  if (budget <= 0) {
    return("Budget must be more than $0.")
  }
  ""
}

# Plain-English description of the limits other than budget, e.g.
# "with 5 or more bedrooms in CollgCr". Used so the no-match message names
# the limit that is actually blocking results.
describe_limits <- function(min_beds, min_baths, neighborhoods, hide_flagged) {
  parts <- c()
  if (min_beds > 0)  parts <- c(parts, paste(min_beds, "or more bedrooms"))
  if (min_baths > 1) parts <- c(parts, paste(min_baths, "or more bathrooms"))
  text <- ""
  if (length(parts) > 0) text <- paste("with", paste(parts, collapse = " and "))
  if (length(neighborhoods) > 0) {
    text <- paste(text, "in", paste(neighborhoods, collapse = ", "))
  }
  if (hide_flagged) text <- paste(text, "with no red flags")
  text <- trimws(text)
  if (text == "") text <- "in the data"
  text
}


# ---- recommend() --------------------------------------------------------------
# Returns a data frame of the top homes, or a character message if the
# inputs cannot be used or nothing matches.

recommend <- function(budget, min_beds = 0, min_baths = 0,
                      neighborhoods = NULL, hide_flagged = FALSE,
                      w_size = 3, w_quality = 3, w_newness = 3, w_value = 3,
                      top_n = 10) {

  msg <- check_budget(budget)
  if (msg != "") return(msg)

  total_w <- w_size + w_quality + w_newness + w_value
  if (total_w == 0) return("Set at least one preference above 0.")

  # Apply every limit except budget first, so a no-match message can say
  # which limit is the problem
  homes <- ames[ames$Bedroom.AbvGr >= min_beds &
                ames$total_baths >= min_baths, ]
  if (length(neighborhoods) > 0) {
    homes <- homes[homes$Neighborhood %in% neighborhoods, ]
  }
  if (hide_flagged) {
    homes <- homes[!homes$any_flag, ]
  }
  limits <- describe_limits(min_beds, min_baths, neighborhoods, hide_flagged)

  if (nrow(homes) == 0) {
    return(paste0("No homes ", limits, " at any price. Try fewer limits."))
  }

  if (min(homes$price) > budget) {
    return(paste0("No homes match within ", scales::dollar(budget),
                  ". The cheapest home ", limits, " is ",
                  scales::dollar(min(homes$price)), ". Try a higher budget."))
  }
  homes <- homes[homes$price <= budget, ]

  homes$s_size    <- rescale01(homes$area)
  homes$s_quality <- rescale01(homes$Overall.Qual)
  homes$s_newness <- 1 - rescale01(homes$age)

  homes$score <- 100 * (w_size * homes$s_size + w_quality * homes$s_quality +
                        w_newness * homes$s_newness + w_value * homes$s_value) / total_w

  homes <- homes[order(homes$score, decreasing = TRUE), ]
  top <- head(homes, top_n)

  data.frame(PID = top$PID,
             neighborhood = top$Neighborhood,
             price = top$price,
             sqft = top$area,
             beds = top$Bedroom.AbvGr,
             baths = top$total_baths,
             quality = top$Overall.Qual,
             age = top$age,
             score = round(top$score, 1),
             note = top$value_label)
}
