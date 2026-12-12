# STAT 184 Final Project
# Step 1: Data cleaning for the Ames Housing data
# Data source: De Cock, D. (2011). Ames, Iowa: Alternative to the Boston
# Housing Data. Journal of Statistics Education, 19(3).
#
# How to run: put ames.csv in the same folder as this script, set that folder
# as your working directory in RStudio (Session > Set Working Directory >
# To Source File Location), then click Source.
# Output: ames_clean.csv, plus checks printed in the console.

ames <- read.csv("ames.csv")
cat("Rows at start:", nrow(ames), "\n")


# ---- 1. Flags for "has this feature" (made BEFORE recoding NA) -------------

ames$has_alley     <- !is.na(ames$Alley)
ames$has_fence     <- !is.na(ames$Fence)
ames$has_pool      <- ames$Pool.Area > 0
ames$has_fireplace <- ames$Fireplaces > 0


# ---- 2. Recode NA to "None" where NA means the feature is missing ----------

ames$Alley[is.na(ames$Alley)]               <- "None"
ames$Fence[is.na(ames$Fence)]               <- "None"
ames$Pool.QC[is.na(ames$Pool.QC)]           <- "None"
ames$Fireplace.Qu[is.na(ames$Fireplace.Qu)] <- "None"

# Check 1: all four should be 0
print(colSums(is.na(ames[, c("Alley", "Fence", "Pool.QC", "Fireplace.Qu")])))

# Check 2: both should be TRUE (NA in the quality column = feature count is 0)
print(all((ames$Pool.QC == "None") == (ames$Pool.Area == 0)))
print(all((ames$Fireplace.Qu == "None") == (ames$Fireplaces == 0)))

# Check 3: Alley has no companion column, so look at where alleys show up.
# If NA meant "unknown" this would be spread evenly. It is not.
print(round(tapply(ames$has_alley, ames$Year.Built < 1940, mean), 3))


# ---- 3. New columns ---------------------------------------------------------

# Age of the house at the time it was sold
ames$age <- ames$Yr.Sold - ames$Year.Built

# A few homes were sold before construction finished, which gives age = -1.
# Treat those as brand new.
cat("Homes with negative age:", sum(ames$age < 0), "\n")
ames$age[ames$age < 0] <- 0

# Basement bathroom NAs are houses with no basement, so they have 0
ames$Bsmt.Full.Bath[is.na(ames$Bsmt.Full.Bath)] <- 0
ames$Bsmt.Half.Bath[is.na(ames$Bsmt.Half.Bath)] <- 0

ames$total_baths <- ames$Full.Bath + ames$Bsmt.Full.Bath +
  0.5 * (ames$Half.Bath + ames$Bsmt.Half.Bath)

ames$price_per_sqft <- ames$price / ames$area
# Remodeled = remodel year after build year. Year.Remod.Add never goes below
# 1950 in this data, so a pre-1950 home with remodel year 1950 was not
# actually remodeled. (Bug fix added in step 3; see AI log.)
cat("Pre-1950 homes with remodel year = 1950:",
    sum(ames$Year.Built < 1950 & ames$Year.Remod.Add == 1950), "\n")
ames$remodeled <- ames$Year.Remod.Add > ames$Year.Built &
  !(ames$Year.Built < 1950 & ames$Year.Remod.Add == 1950)

# Sale.Type has extra spaces in it ("WD "), so remove them
ames$Sale.Type <- trimws(ames$Sale.Type)


# ---- 3b. Columns we will NOT use, and why ----------------------------------

# Garage.Yr.Blt: one obvious typo (2207). Fix it so the saved file is honest.
cat("Garage years after year sold:", sum(ames$Garage.Yr.Blt > ames$Yr.Sold, na.rm = TRUE), "\n")
ames$Garage.Yr.Blt[ames$Garage.Yr.Blt == 2207] <- 2007

# NA here mostly means no garage, and it is 0.84 correlated with Year.Built,
# so it adds little. Garage.Cars covers the garage instead.
cat("Garage year NA:", sum(is.na(ames$Garage.Yr.Blt)),
    " of those with 0 garage cars:", sum(is.na(ames$Garage.Yr.Blt) & ames$Garage.Cars == 0, na.rm = TRUE), "\n")
cat("cor(Garage.Yr.Blt, Year.Built):",
    round(cor(ames$Garage.Yr.Blt, ames$Year.Built, use = "complete.obs"), 2), "\n")
ames$Garage.Yr.Blt <- NULL

# Lot.Frontage: truly missing (every lot touches a street), and missing far
# more often on cul-de-sacs, so filling with an average would be biased.
# Lot.Area has no NAs and measures lot size, so use that instead.
print(round(tapply(is.na(ames$Lot.Frontage), ames$Lot.Config, mean), 2))
ames$Lot.Frontage <- NULL


# ---- 4. Filter rows ---------------------------------------------------------

# Keep regular market sales: Normal, plus Partial (new homes sold before they
# were finished). Drop foreclosures/short sales, family sales, land deals.
before <- nrow(ames)
ames <- ames[ames$Sale.Condition %in% c("Normal", "Partial"), ]
cat("Dropped for sale condition:", before - nrow(ames), "\n")

# The data's author recommends removing houses over 4000 sq ft
before <- nrow(ames)
ames <- ames[ames$area <= 4000, ]
cat("Dropped for area > 4000:", before - nrow(ames), "\n")

# Drop rows still missing a value we plan to use in the model
model_cols <- c("price", "area", "Overall.Qual", "age", "Garage.Cars",
                "Full.Bath", "total_baths", "Total.Bsmt.SF",
                "Bedroom.AbvGr", "Neighborhood")
before <- nrow(ames)
ames <- ames[complete.cases(ames[, model_cols]), ]
cat("Dropped for missing model values:", before - nrow(ames), "\n")

cat("Rows after cleaning:", nrow(ames), "\n")
summary(ames[, c("price", "area", "age", "total_baths", "price_per_sqft")])


# ---- 5. Does the meaning of Alley / Fence NA matter? ------------------------
#
# Decision rule (written before running):
#   A. F-test p >= 0.05:
#        the flags add nothing. Leave them out of the model.
#   B. F-test p < 0.05 BUT adjusted R2 changes by less than 0.01:
#        with ~2,500 rows even tiny effects become "significant", so look at
#        size. If both flag coefficients are under $5,000 (about 3% of the
#        median price), call it significant but not meaningful: leave them out
#        of the model and mention it in the report. If either is $5,000 or
#        more, keep that flag and list the unclear NA meaning as a limitation.
#   C. Adjusted R2 changes by 0.01 or more:
#        the flags matter. Keep them and list the NA meaning as a limitation.
# Also: if any main coefficient moves 5% or more, note it in the report.

m1 <- lm(price ~ area + Overall.Qual + age + Garage.Cars + Full.Bath +
           Neighborhood, data = ames)
m2 <- lm(price ~ area + Overall.Qual + age + Garage.Cars + Full.Bath +
           Neighborhood + has_alley + has_fence, data = ames)

cat("Rows used, m1 and m2:", nobs(m1), nobs(m2), "\n")  # must be equal

adj1 <- summary(m1)$adj.r.squared
adj2 <- summary(m2)$adj.r.squared
rse1 <- summary(m1)$sigma
rse2 <- summary(m2)$sigma
f_p  <- anova(m1, m2)[2, "Pr(>F)"]

cat("Adjusted R2:", round(adj1, 4), "->", round(adj2, 4),
    " change:", round(adj2 - adj1, 4), "\n")
cat("Residual SE: $", round(rse1), "-> $", round(rse2), "\n")
cat("F-test p-value:", signif(f_p, 3), "\n")

print(round(summary(m2)$coefficients[c("has_alleyTRUE", "has_fenceTRUE"), ], 4))

keep <- c("area", "Overall.Qual", "age", "Garage.Cars", "Full.Bath")
print(round(cbind(without = coef(m1)[keep],
                  with = coef(m2)[keep],
                  pct_change = 100 * (coef(m2)[keep] - coef(m1)[keep]) /
                    coef(m1)[keep]), 2))

flag_size <- abs(coef(m2)[c("has_alleyTRUE", "has_fenceTRUE")])

if (f_p >= 0.05) {
  cat("Rule A: flags add nothing. Leave them out.\n")
} else if (abs(adj2 - adj1) < 0.01) {
  if (all(flag_size < 5000)) {
    cat("Rule B: significant but tiny. Leave them out, mention in report.\n")
  } else {
    cat("Rule B: significant and at least one is $5,000+. Keep it,",
        "list NA meaning as a limitation.\n")
  }
} else {
  cat("Rule C: flags matter. Keep them, list NA meaning as a limitation.\n")
}


# ---- 6. Save ----------------------------------------------------------------

write.csv(ames, "ames_clean.csv", row.names = FALSE)
cat("Saved ames_clean.csv\n")
