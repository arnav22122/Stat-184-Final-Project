# STAT 184 Final Project
# Step 4 tests for recommend()
#
# Loads the same recommend() the Shiny app uses, then checks it.
# How to run: same folder as 04_recommend.R and ames_scored.csv, set
# working directory to that folder, click Source.

source("04_recommend.R")

# ---- Test cases (expected results written before running) -------------------

# Test 1: no home over budget may appear
r1 <- recommend(budget = 150000, min_beds = 3)
print(r1)
cat("Test 1, max price:", max(r1$price), " (must be <= 150000)\n")
cat("Test 1, min beds:", min(r1$beds), " (must be >= 3)\n")

# Test 1b: same search with red-flag homes hidden. Should drop the five
# Edwards townhouses (one 2004 development, all rated Maj1 functional)
r1b <- recommend(budget = 150000, min_beds = 3, hide_flagged = TRUE)
print(r1b)
cat("Test 1b, flagged homes shown:", sum(grepl("but:", r1b$note)), " (must be 0)\n")

# Test 2: neighborhood filter only returns that neighborhood
r2 <- recommend(budget = 300000, neighborhoods = "CollgCr")
cat("Test 2 neighborhoods:", unique(r2$neighborhood), " (must be CollgCr only)\n")

# Test 3: all weight on size -> top home should be the biggest that fits
r3 <- recommend(budget = 250000, w_size = 1, w_quality = 0, w_newness = 0, w_value = 0)
biggest <- max(ames$area[ames$price <= 250000])
cat("Test 3 top sqft:", r3$sqft[1], " biggest under budget:", biggest, " (must match)\n")

# Test 4: layer 4 -- with all weight on value, no flagged or unusual home
# should rank above a clean one
r4 <- recommend(budget = 400000, w_size = 0, w_quality = 0, w_newness = 0, w_value = 1)
print(r4[, c("price", "score", "note")])
cat("Test 4 notes:", unique(r4$note), " (must all be 'Priced below similar homes')\n")

# Test 5: no-match messages must name the limit that blocks results
# (expected messages written before running; cheapest 5+ bedroom home is
# $90,000, cheapest home overall is $35,000)
expect5  <- "No homes match within $50,000. The cheapest home with 5 or more bedrooms is $90,000. Try a higher budget."
expect5b <- "No homes match within $20,000. The cheapest home in the data is $35,000. Try a higher budget."
r5  <- recommend(budget = 50000, min_beds = 5)
r5b <- recommend(budget = 20000)
cat("Test 5,  5+ beds under 50k:", ifelse(identical(r5, expect5), "pass", paste("FAIL:", r5)), "\n")
cat("Test 5b, any home under 20k:", ifelse(identical(r5b, expect5b), "pass", paste("FAIL:", r5b)), "\n")

# Test 5c: bad inputs return the right message
cat("Test 5c, NA:      ", recommend(budget = NA), "\n")
cat("Test 5c, -5:      ", recommend(budget = -5), "\n")
cat("Test 5c, weights 0:", recommend(budget = 200000, w_size = 0, w_quality = 0,
                                       w_newness = 0, w_value = 0), "\n")

# Test 6: value should not take over the list at default weights
# (at least 5 of the top 10 the same as with value turned off)
for (b in c(150000, 200000, 250000, 300000, 400000)) {
  with_value <- recommend(budget = b, min_beds = 3)
  no_value   <- recommend(budget = b, min_beds = 3, w_value = 0)
  same <- length(intersect(with_value$PID, no_value$PID))
  cat("Test 6, budget", format(b, big.mark = ",", scientific = FALSE), ": same homes in top 10 =", same,
      ifelse(same >= 5, "(pass)", "(FAIL)"), "\n")
}
