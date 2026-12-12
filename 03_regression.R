# STAT 184 Final Project
# Step 3: Regression
#
# Reads ames_clean.csv (from 01_clean.R) and does not change it.
# How to run: same folder as ames_clean.csv, set working directory to
# that folder, click Source.
# Output: coefficient table and checks in the console, residual plots in
# the plots folder, and ames_scored.csv (each home's predicted price),
# which the recommender will use.
#
# Decisions written BEFORE running:
#   1. Bathrooms: use total_baths, not Full.Bath. Full.Bath came out
#      negative earlier because it moves with area (r = 0.64). If
#      total_baths is also negative, look into it before going on.
#   2. Neighborhoods with fewer than 20 sales are grouped as "Other",
#      same cutoff as step 2. This also stops the test set from having a
#      neighborhood the model never saw.
#   3. price vs log(price): fit both, test both on 20% of homes held out.
#      Use log(price) only if its test error in dollars is at least 2%
#      lower. Otherwise use plain price, since it is easier to explain.
#   4. Lot size: use log(Lot.Area), not raw Lot.Area. A few huge lots (up to
#      215,245 sq ft) pull a raw term around. Checked on 50 random splits in
#      03b_lot_area_check.R.
#   6. has_alley dropped. Once lot size was in the model its p-value went
#      to 0.91, then 0.33 with condition added. The step 1 "alley effect"
#      was really small lots.
#   5. Condition: add Overall.Cond, a functional-issue flag, Central.Air and
#      kitchen quality. Without them, 56% of "bargains" had a problem the
#      model could not see, vs 27% of other homes.

library(ggplot2)

ames <- read.csv("ames_clean.csv")
cat("Rows read:", nrow(ames), "\n")   # should be 2654
cat("Homes counted as remodeled:", sum(ames$remodeled), "\n")

dir.create("plots", showWarnings = FALSE)


# ---- 1. Group small neighborhoods -------------------------------------------

counts <- table(ames$Neighborhood)
big_hoods <- names(counts[counts >= 20])
ames$hood <- ifelse(ames$Neighborhood %in% big_hoods, ames$Neighborhood, "Other")
cat("Homes in 'Other':", sum(ames$hood == "Other"), "\n")


# ---- 1b. Condition columns --------------------------------------------------

# Functional: "Typ" is normal, anything else means damage or deductions
ames$functional_issue <- ames$Functional != "Typ"

# Only 1 kitchen is rated Po, so group it with Fa
ames$kitchen <- ifelse(ames$Kitchen.Qual == "Po", "Fa", ames$Kitchen.Qual)
print(table(ames$kitchen))


# ---- 2. Split into training (80%) and test (20%) ----------------------------

set.seed(184)
test_rows <- sample(nrow(ames), size = round(0.2 * nrow(ames)))
train <- ames[-test_rows, ]
test  <- ames[test_rows, ]
cat("Training rows:", nrow(train), " Test rows:", nrow(test), "\n")

f_price <- price ~ area + Overall.Qual + age + Garage.Cars + total_baths +
  Total.Bsmt.SF + log(Lot.Area) + hood + remodeled +
  Overall.Cond + functional_issue + Central.Air + kitchen
f_log   <- log(price) ~ area + Overall.Qual + age + Garage.Cars + total_baths +
  Total.Bsmt.SF + log(Lot.Area) + hood + remodeled +
  Overall.Cond + functional_issue + Central.Air + kitchen

m_price <- lm(f_price, data = train)
m_log   <- lm(f_log, data = train)


# ---- 3. Compare the two on the test homes (error in dollars) ----------------

pred_price <- predict(m_price, newdata = test)
pred_log   <- exp(predict(m_log, newdata = test))   # back to dollars

rmse_price <- sqrt(mean((test$price - pred_price)^2))
rmse_log   <- sqrt(mean((test$price - pred_log)^2))
mae_price  <- mean(abs(test$price - pred_price))
mae_log    <- mean(abs(test$price - pred_log))

cat("Test RMSE  price model: $", round(rmse_price), "  log model: $", round(rmse_log), "\n")
cat("Test MAE   price model: $", round(mae_price), "  log model: $", round(mae_log), "\n")

pct_better <- 100 * (rmse_price - rmse_log) / rmse_price
cat("Log model RMSE is", round(pct_better, 1), "% lower\n")

if (pct_better >= 2) {
  cat("Decision: use log(price)\n")
  use_log <- TRUE
} else {
  cat("Decision: use plain price\n")
  use_log <- FALSE
}


# ---- 4. Residual plots for both (from the training fit) ---------------------

res_df <- data.frame(
  fitted = c(fitted(m_price), exp(fitted(m_log))),
  resid  = c(resid(m_price), train$price - exp(fitted(m_log))),
  model  = rep(c("price", "log(price)"), each = nrow(train))
)

p5 <- ggplot(res_df, aes(x = fitted, y = resid)) +
  geom_point(alpha = 0.3) +
  geom_hline(yintercept = 0, color = "red") +
  facet_wrap(~ model) +
  scale_x_continuous(labels = scales::dollar) +
  scale_y_continuous(labels = scales::dollar) +
  labs(title = "Residuals vs predicted price (training homes)",
       x = "Predicted price", y = "Actual minus predicted")
print(p5)
ggsave("plots/05_residuals.png", p5, width = 9, height = 4.5)


# ---- 5. Final model on all homes --------------------------------------------

if (use_log) {
  final <- lm(f_log, data = ames)
  ames$predicted_price <- exp(fitted(final))
} else {
  final <- lm(f_price, data = ames)
  ames$predicted_price <- fitted(final)
}

cat("\nFinal model, all", nobs(final), "homes\n")
cat("R-squared:", round(summary(final)$r.squared, 4),
    " Adjusted R-squared:", round(summary(final)$adj.r.squared, 4), "\n")

# Main coefficients (neighborhood effects are compared to the baseline one)
main <- c("area", "Overall.Qual", "age", "Garage.Cars", "total_baths",
          "Total.Bsmt.SF", "log(Lot.Area)", "remodeledTRUE",
          "Overall.Cond", "functional_issueTRUE", "Central.AirY")
coef_table <- summary(final)$coefficients[main, c(1, 4)]
colnames(coef_table) <- c("estimate", "p_value")
print(signif(coef_table, 4))

if (use_log) {
  cat("(log model: 100 * estimate is roughly the % change in price)\n")
}

# Check from decision 1
if (coef(final)["total_baths"] < 0) {
  cat("WARNING: total_baths is negative. Look into this before going on.\n")
}


# ---- 6. Sanity checks -------------------------------------------------------

# Predicted prices should be in a believable range
print(summary(ames$predicted_price))

# Two example homes: actual vs predicted
ex <- ames[c(1, 2), c("Neighborhood", "area", "Overall.Qual", "age", "price",
                       "predicted_price")]
ex$predicted_price <- round(ex$predicted_price)
print(ex, row.names = FALSE)


# ---- 7. Value gap for the recommender ---------------------------------------

# Positive gap = home sold for less than the model expects
ames$value_gap     <- ames$predicted_price - ames$price
ames$value_gap_pct <- 100 * ames$value_gap / ames$predicted_price


# ---- 8. Red flags the model still does not cover (layer 2) ------------------

ames$flag_low_cond <- ames$Overall.Cond <= 4
ames$flag_function <- ames$functional_issue
ames$flag_kitchen  <- ames$Kitchen.Qual %in% c("Fa", "Po")
ames$flag_heating  <- ames$Heating.QC %in% c("Fa", "Po")
ames$flag_no_ac    <- ames$Central.Air == "N"
ames$flag_wiring   <- ames$Electrical != "SBrkr"
ames$flag_traffic  <- ames$Condition.1 %in% c("Artery", "Feedr", "RRAn", "RRAe", "RRNn", "RRNe") |
                      ames$Condition.2 %in% c("Artery", "Feedr", "RRAn", "RRAe", "RRNn", "RRNe")
ames$flag_exterior <- ames$Exter.Cond %in% c("Fa", "Po")
ames$flag_driveway <- ames$Paved.Drive != "Y"

flag_cols <- c("flag_low_cond", "flag_function", "flag_kitchen", "flag_heating",
               "flag_no_ac", "flag_wiring", "flag_traffic", "flag_exterior",
               "flag_driveway")
flag_text <- c("below average condition", "damage or functional issues",
               "fair or poor kitchen", "fair or poor heating", "no central air",
               "older wiring", "next to busy road or railroad",
               "fair or poor exterior", "unpaved driveway")

ames$any_flag <- rowSums(ames[, flag_cols]) > 0

# Plain-English list of a home's flags, e.g. "no central air; older wiring"
ames$flag_reasons <- ""
for (i in 1:length(flag_cols)) {
  has_it <- ames[, flag_cols[i]]
  ames$flag_reasons <- ifelse(has_it,
                              paste0(ames$flag_reasons, flag_text[i], "; "),
                              ames$flag_reasons)
}
ames$flag_reasons <- sub("; $", "", ames$flag_reasons)


# ---- 9. Value labels (layers 2 and 3) ---------------------------------------

# 25%+ below prediction: too big to trust, more likely a problem or bad data
# 10-25% below with a red flag: show the reason instead of calling it a deal
# 10-25% below with no red flag: priced below similar homes
ames$value_label <- ""
ames$value_label[ames$value_gap_pct >= 10 & ames$any_flag] <-
  paste("Priced low, but:", ames$flag_reasons[ames$value_gap_pct >= 10 & ames$any_flag])
ames$value_label[ames$value_gap_pct >= 10 & !ames$any_flag] <- "Priced below similar homes"
ames$value_label[ames$value_gap_pct >= 25] <- "Unusual price, check the listing"

ames$value_type <- "none"
ames$value_type[ames$value_gap_pct >= 10 & ames$any_flag]  <- "low, with red flags"
ames$value_type[ames$value_gap_pct >= 10 & !ames$any_flag] <- "below similar homes"
ames$value_type[ames$value_gap_pct >= 25]                  <- "unusual, check listing"
cat("\nValue labels:\n")
print(table(ames$value_type))


# ---- 10. Check: did the condition variables help? ---------------------------

# Refit the model WITHOUT the condition variables, for comparison only
f_old <- log(price) ~ area + Overall.Qual + age + Garage.Cars + total_baths +
  Total.Bsmt.SF + log(Lot.Area) + hood + remodeled
old <- lm(f_old, data = ames)
old_gap_pct <- 100 * (exp(fitted(old)) - ames$price) / exp(fitted(old))

old_low <- old_gap_pct >= 10
new_low <- ames$value_gap_pct >= 10

cat("\nAdjusted R-squared without / with condition:",
    round(summary(old)$adj.r.squared, 4), "/",
    round(summary(final)$adj.r.squared, 4), "\n")
cat("Homes 10%+ below prediction, old / new model:", sum(old_low), "/", sum(new_low), "\n")
# Four flags overlap with variables now IN the model (Overall.Cond,
# functional issue, kitchen, central air), so the model was built to
# explain them and their drop proves little. The other five are NOT in
# the model, so they are the independent check.
in_model_flags <- c("flag_low_cond", "flag_function", "flag_kitchen", "flag_no_ac")
indep_flags    <- c("flag_heating", "flag_wiring", "flag_traffic",
                    "flag_exterior", "flag_driveway")
any_in_model <- rowSums(ames[, in_model_flags]) > 0
any_indep    <- rowSums(ames[, indep_flags]) > 0

flag_check <- data.frame(
  flags = c("all 9", "4 in the model", "5 independent"),
  old_low_priced = c(mean(ames$any_flag[old_low]), mean(any_in_model[old_low]), mean(any_indep[old_low])),
  old_others     = c(mean(ames$any_flag[!old_low]), mean(any_in_model[!old_low]), mean(any_indep[!old_low])),
  new_low_priced = c(mean(ames$any_flag[new_low]), mean(any_in_model[new_low]), mean(any_indep[new_low])),
  new_others     = c(mean(ames$any_flag[!new_low]), mean(any_in_model[!new_low]), mean(any_indep[!new_low]))
)
flag_check[, 2:5] <- round(100 * flag_check[, 2:5], 1)
cat("\n% of homes with a red flag:\n")
print(flag_check, row.names = FALSE)

# Save the numbers the report quotes, so it never retypes them
saveRDS(list(rmse_price = rmse_price, rmse_log = rmse_log,
             mae_price = mae_price, mae_log = mae_log,
             pct_better = pct_better,
             r2 = summary(final)$r.squared,
             adj_r2 = summary(final)$adj.r.squared,
             adj_r2_no_condition = summary(old)$adj.r.squared,
             coef_table = coef_table,
             n_low_old = sum(old_low), n_low_new = sum(new_low),
             flag_check = flag_check,
             value_types = table(ames$value_type)),
        "model_results.rds")

write.csv(ames, "ames_scored.csv", row.names = FALSE)
cat("Saved ames_scored.csv\n")
