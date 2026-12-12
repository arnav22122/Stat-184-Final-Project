# STAT 184 Final Project
# Step 3b: Lot size check (decision 4 in 03_regression.R)
#
# Should lot size go in the model, and as raw Lot.Area or log(Lot.Area)?
# Fits the final model three ways (no lot term, raw, log) on 50 random
# 80/20 splits and compares test error in dollars.
# How to run: same folder as ames_clean.csv, set working directory there,
# click Source. Takes a few seconds.

ames <- read.csv("ames_clean.csv")

cat("Largest lots:", sort(ames$Lot.Area, decreasing = TRUE)[1:3], "\n")
cat("Median lot:", median(ames$Lot.Area), "\n")
cat("cor(price, Lot.Area):", round(cor(ames$price, ames$Lot.Area), 2),
    "  cor(log price, log Lot.Area):",
    round(cor(log(ames$price), log(ames$Lot.Area)), 2), "\n")

# Same setup as 03_regression.R
counts <- table(ames$Neighborhood)
big_hoods <- names(counts[counts >= 20])
ames$hood <- ifelse(ames$Neighborhood %in% big_hoods, ames$Neighborhood, "Other")
ames$functional_issue <- ames$Functional != "Typ"
ames$kitchen <- ifelse(ames$Kitchen.Qual == "Po", "Fa", ames$Kitchen.Qual)

base <- paste("log(price) ~ area + Overall.Qual + age + Garage.Cars + total_baths +",
              "Total.Bsmt.SF + hood + remodeled + Overall.Cond + functional_issue +",
              "Central.Air + kitchen")
forms <- list(none = base,
              raw  = paste(base, "+ Lot.Area"),
              log  = paste(base, "+ log(Lot.Area)"))

results <- data.frame(none = numeric(50), raw = numeric(50), log = numeric(50))

for (s in 1:50) {
  set.seed(s)
  test_rows <- sample(nrow(ames), size = round(0.2 * nrow(ames)))
  train <- ames[-test_rows, ]
  test  <- ames[test_rows, ]
  for (k in names(forms)) {
    m <- lm(as.formula(forms[[k]]), data = train)
    pred <- exp(predict(m, newdata = test))
    results[s, k] <- sqrt(mean((test$price - pred)^2))
  }
}

summary_table <- data.frame(
  lot_term = names(forms),
  median_rmse = round(sapply(results, median)),
  worst_rmse  = round(sapply(results, max))
)
print(summary_table, row.names = FALSE)

cat("log lot beat no lot term in", sum(results$log < results$none), "of 50 splits\n")
cat("raw lot was worse than no lot term in", sum(results$raw > results$none), "of 50 splits\n")

saveRDS(summary_table, "lot_check.rds")
