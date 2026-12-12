# STAT 184 Final Project
# Step 2: Exploration and visuals
#
# Reads ames_clean.csv (made by 01_clean.R) and does not change it.
# How to run: same folder as ames_clean.csv, set working directory to
# that folder, click Source. Charts show in the Plots pane and are also
# saved as PNG files in a "plots" folder.

library(ggplot2)

ames <- read.csv("ames_clean.csv")
cat("Rows read:", nrow(ames), "\n")   # should be 2654

dir.create("plots", showWarnings = FALSE)


# ---- 0. Price on its own ----------------------------------------------------

cat("Mean price:  ", round(mean(ames$price)), "\n")
cat("Median price:", median(ames$price), "\n")

p0 <- ggplot(ames, aes(x = price)) +
  geom_histogram(bins = 40, fill = "steelblue", color = "white") +
  scale_x_continuous(labels = scales::dollar) +
  labs(title = "Distribution of sale prices",
       x = "Sale price", y = "Number of homes")
print(p0)
ggsave("plots/00_price_histogram.png", p0, width = 7, height = 4.5)


# ---- Q1. Neighborhoods by price per square foot (20+ sales only) -----------

counts <- table(ames$Neighborhood)
big_hoods <- names(counts[counts >= 20])
cat("Neighborhoods with 20+ sales:", length(big_hoods), "of", length(counts), "\n")
cat("Left out (under 20 sales):", names(counts[counts < 20]), "\n")

hoods <- ames[ames$Neighborhood %in% big_hoods, ]

hood_table <- aggregate(price_per_sqft ~ Neighborhood, data = hoods, FUN = median)
names(hood_table)[2] <- "median_ppsf"
hood_table$sales <- as.numeric(counts[hood_table$Neighborhood])
hood_table <- hood_table[order(hood_table$median_ppsf, decreasing = TRUE), ]
hood_table$median_ppsf <- round(hood_table$median_ppsf, 2)
print(hood_table, row.names = FALSE)

p1 <- ggplot(hoods, aes(x = reorder(Neighborhood, price_per_sqft, FUN = median),
                        y = price_per_sqft)) +
  geom_boxplot(fill = "lightblue") +
  coord_flip() +
  scale_y_continuous(labels = scales::dollar) +
  labs(title = "Price per square foot by neighborhood (20+ sales)",
       x = "Neighborhood", y = "Price per square foot")
print(p1)
ggsave("plots/01_neighborhoods.png", p1, width = 7, height = 6)


# ---- Q2. Overall quality ----------------------------------------------------

qual_table <- aggregate(price ~ Overall.Qual, data = ames, FUN = median)
names(qual_table)[2] <- "median_price"
qual_table$homes <- as.numeric(table(ames$Overall.Qual)[as.character(qual_table$Overall.Qual)])
print(qual_table, row.names = FALSE)

p2 <- ggplot(ames, aes(x = factor(Overall.Qual), y = price)) +
  geom_boxplot(fill = "lightblue") +
  scale_y_continuous(labels = scales::dollar) +
  labs(title = "Sale price by overall quality rating",
       x = "Overall quality (1 = very poor, 10 = very excellent)",
       y = "Sale price")
print(p2)
ggsave("plots/02_quality.png", p2, width = 7, height = 4.5)


# ---- Q3. Age and remodeling, by price per square foot -----------------------

# "remodeled" comes from 01_clean.R (with the 1950 fix).
cat("Homes counted as remodeled:", sum(ames$remodeled), "\n")

# Remodeled homes are older on average, so compare within age groups.
ames$age_group <- cut(ames$age, breaks = c(-1, 10, 30, 50, 75, 150),
                      labels = c("0-10", "11-30", "31-50", "51-75", "76+"))

age_table <- aggregate(price_per_sqft ~ age_group + remodeled, data = ames, FUN = median)
age_table$homes <- aggregate(price_per_sqft ~ age_group + remodeled,
                             data = ames, FUN = length)$price_per_sqft
age_table$price_per_sqft <- round(age_table$price_per_sqft, 2)
print(age_table, row.names = FALSE)

p3 <- ggplot(ames, aes(x = age_group, y = price_per_sqft, fill = remodeled)) +
  geom_boxplot() +
  scale_y_continuous(labels = scales::dollar) +
  scale_fill_manual(values = c("FALSE" = "grey80", "TRUE" = "steelblue"),
                    labels = c("Not remodeled", "Remodeled")) +
  labs(title = "Price per square foot by age and remodeling",
       x = "Age of home when sold (years)", y = "Price per square foot",
       fill = "")
print(p3)
ggsave("plots/03_age_remodel.png", p3, width = 7, height = 4.5)


# ---- Q4. Sales per year next to the median price ----------------------------

# Note: the data stops in July 2010, so 2010 is a partial year.
cat("Last month sold in each year:\n")
print(tapply(ames$Mo.Sold, ames$Yr.Sold, max))

year_table <- aggregate(price ~ Yr.Sold, data = ames, FUN = median)
names(year_table)[2] <- "median_price"
year_table$sales <- as.numeric(table(ames$Yr.Sold)[as.character(year_table$Yr.Sold)])
print(year_table, row.names = FALSE)

# Bars = number of sales, label on each bar = median price that year
p4 <- ggplot(year_table, aes(x = factor(Yr.Sold), y = sales)) +
  geom_col(fill = "steelblue") +
  geom_text(aes(label = paste("Median", scales::dollar(median_price))),
            vjust = -0.5, size = 3.5) +
  scale_y_continuous(limits = c(0, max(year_table$sales) * 1.15)) +
  labs(title = "Sales per year, with median sale price",
       subtitle = "2010 only covers January to July",
       x = "Year sold", y = "Number of sales")
print(p4)
ggsave("plots/04_sales_by_year.png", p4, width = 7, height = 4.5)


# ---- 5. Correlations among model columns ------------------------------------

num_cols <- c("price", "area", "Overall.Qual", "age", "Garage.Cars",
              "Full.Bath", "total_baths", "Total.Bsmt.SF", "Bedroom.AbvGr")
print(round(cor(ames[, num_cols]), 2))

cat("Done. Charts saved in the plots folder.\n")
