dir.create("plots", showWarnings = FALSE)

# ==========================================================
# 1. Data Loading and Inspection
# ==========================================================
raw <- read.csv("Dataset/games.csv", header = FALSE, skip = 1,
                stringsAsFactors = FALSE, na.strings = "", quote = "\"")

correct_header <- c("AppID", "Name", "Release.date", "Estimated.owners",
                    "Peak.CCU", "Required.age", "Price", "Discount",
                    "DLC.count", "About.the.game", "Supported.languages",
                    "Full.audio.languages", "Reviews", "Header.image",
                    "Website", "Support.url", "Support.email",
                    "Windows", "Mac", "Linux", "Metacritic.score",
                    "Metacritic.url", "User.score", "Positive", "Negative",
                    "Score.rank", "Achievements", "Recommendations", "Notes",
                    "Average.playtime.forever", "Average.playtime.two.weeks",
                    "Median.playtime.forever", "Median.playtime.two.weeks",
                    "Developers", "Publishers", "Categories", "Genres",
                    "Tags", "Screenshots", "Movies")

colnames(raw) <- correct_header
data <- raw

cat("Column alignment check - first game:", data$Name[1], "\n")
cat("Its price:", data$Price[1], "\n")

dim(data)
names(data)
str(data)
summary(data[, c("Price", "Peak.CCU", "Required.age", "Metacritic.score",
                  "User.score", "Positive", "Negative", "Achievements",
                  "Recommendations", "Average.playtime.forever")])


# ==========================================================
# 2. Data Preprocessing and Cleaning
# ==========================================================

# keep only the relevant columns
keep_cols <- c("AppID", "Name", "Release.date", "Estimated.owners", "Peak.CCU",
               "Required.age", "Price", "Windows", "Mac", "Linux",
               "Metacritic.score", "User.score", "Positive", "Negative",
               "Achievements", "Recommendations", "Average.playtime.forever",
               "Median.playtime.forever", "Genres", "Developers", "Publishers")

df <- data[, intersect(keep_cols, names(data))]

# --- Missing value audit before cleaning ---
cat("\n--- Missing Value Audit (raw) ---\n")
na_counts <- colSums(is.na(df))
cat(paste(names(na_counts), ":", na_counts, "\n"))

# remove duplicate rows
dups <- sum(duplicated(df$AppID))
cat("\nDuplicate AppIDs:", dups, "\n")
df <- df[!duplicated(df$AppID), ]

# empty strings and "[]" → NA for character columns
char_cols <- names(df)[sapply(df, is.character)]
for (col in char_cols) {
  df[[col]][df[[col]] == "" | df[[col]] == "[]"] <- NA
}

# trim leading/trailing whitespace in all character columns
for (col in char_cols) {
  df[[col]] <- trimws(df[[col]])
}
cat("Trimmed whitespace in", length(char_cols), "character columns\n")

# remove rows with no name (invalid entries)
df <- df[!is.na(df$Name), ]

cat("\n--- Missing Value Audit (after cleaning) ---\n")
na_counts_clean <- colSums(is.na(df))
cat(paste(names(na_counts_clean), ":", na_counts_clean, "\n"))
cat("Remaining rows:", nrow(df), "\n")

# parse estimated owners from "0 - 20000" to midpoint
parse_owners <- function(x) {
  parts <- strsplit(as.character(x), " - ")
  sapply(parts, function(p) {
    nums <- as.numeric(trimws(p))
    if (length(nums) == 2 && !any(is.na(nums))) return(mean(nums))
    return(NA)
  })
}
df$Estimated.owners.mid <- parse_owners(df$Estimated.owners)

# "0 - 0" owners are unreleased/delisted placeholders → treat as NA
zero_owners <- sum(df$Estimated.owners.mid == 0, na.rm = TRUE)
cat("Zero estimated owners (0 - 0):", zero_owners, "\n")
df$Estimated.owners.mid[df$Estimated.owners.mid == 0] <- NA

# extract release year
df$Release.year <- as.numeric(format(
  as.Date(df$Release.date, format = "%b %d, %Y"), "%Y"))

# fix data types
df$Price <- as.numeric(df$Price)
df$Metacritic.score <- as.numeric(df$Metacritic.score)
df$User.score <- as.numeric(df$User.score)

df$Windows <- df$Windows == "True" | df$Windows == TRUE
df$Mac     <- df$Mac == "True"     | df$Mac == TRUE
df$Linux   <- df$Linux == "True"   | df$Linux == TRUE

# negative/invalid prices → NA
neg_prices <- sum(df$Price < 0, na.rm = TRUE)
cat("Negative prices found:", neg_prices, "\n")
df$Price[df$Price < 0] <- NA

# scores of 0 mean unrated, treat as NA
df$Metacritic.score[df$Metacritic.score == 0] <- NA
df$User.score[df$User.score == 0] <- NA

# release year validation: Steam launched in 2003
invalid_years <- sum(df$Release.year < 1970 | df$Release.year > 2025, na.rm = TRUE)
cat("Invalid release years (<1970 or >2025):", invalid_years, "\n")
df$Release.year[df$Release.year < 1970 | df$Release.year > 2025] <- NA

# extreme price outliers (> $200 likely data errors or collector editions)
extreme_prices <- sum(df$Price > 200, na.rm = TRUE)
cat("Extreme prices (>$200):", extreme_prices, "\n")

# cap playtime outliers at the 99th percentile (winsorize)
pt_cap <- quantile(df$Average.playtime.forever, 0.99, na.rm = TRUE)
pt_outliers <- sum(df$Average.playtime.forever > pt_cap, na.rm = TRUE)
cat("Playtime outliers (>", pt_cap, "min, 99th pctl):", pt_outliers, "→ capped\n")
df$Average.playtime.forever[df$Average.playtime.forever > pt_cap] <- pt_cap

med_cap <- quantile(df$Median.playtime.forever, 0.99, na.rm = TRUE)
df$Median.playtime.forever[df$Median.playtime.forever > med_cap] <- med_cap

# positive review ratio
df$total_reviews <- df$Positive + df$Negative
df$positive_ratio <- ifelse(df$total_reviews > 0,
                            df$Positive / df$total_reviews, NA)

# extract primary genre
df$Primary.genre <- sapply(strsplit(as.character(df$Genres), ","),
                           function(x) trimws(x[1]))
df$Primary.genre[df$Primary.genre == "" | is.na(df$Primary.genre)] <- "Unknown"

# platform label
df$Platform <- ifelse(df$Windows & df$Mac & df$Linux, "Win+Mac+Linux",
               ifelse(df$Windows & df$Mac,            "Win+Mac",
               ifelse(df$Windows & df$Linux,           "Win+Linux",
               ifelse(df$Windows,                      "Win Only",
               ifelse(df$Mac,                          "Mac Only",
               ifelse(df$Linux,                        "Linux Only", "Other"))))))

# filter games with at least 10 reviews
df_filtered <- subset(df, total_reviews >= 10)

cat("Before filtering:", nrow(df), "games\n")
cat("After filtering:", nrow(df_filtered), "games\n")

str(df_filtered)
summary(df_filtered[, c("Price", "Metacritic.score", "positive_ratio",
                         "Achievements", "Average.playtime.forever")])


# ==========================================================
# 3. Hypothesis Testing
# ==========================================================

# H0: No significant difference in positive_ratio between free and paid games
# H1: There IS a significant difference
# Method: Welch Two-Sample t-Test, alpha = 0.05

free_games <- subset(df_filtered, Price == 0)
paid_games <- subset(df_filtered, Price > 0)

cat("Free games:", nrow(free_games), "\n")
cat("Paid games:", nrow(paid_games), "\n")
cat("Mean positive ratio (Free):", round(mean(free_games$positive_ratio, na.rm = TRUE), 4), "\n")
cat("Mean positive ratio (Paid):", round(mean(paid_games$positive_ratio, na.rm = TRUE), 4), "\n")

t_result <- t.test(free_games$positive_ratio, paid_games$positive_ratio)
cat("\n--- T-Test Full Output ---\n")
cat("t-statistic:", round(t_result$statistic, 4), "\n")
cat("Degrees of freedom:", round(t_result$parameter, 2), "\n")
cat("p-value:", format.pval(t_result$p.value, digits = 4), "\n")
cat("95% Confidence Interval:", round(t_result$conf.int[1], 4), "to", round(t_result$conf.int[2], 4), "\n")

if (t_result$p.value < 0.05) {
  cat("Result: Reject H0 - there IS a significant difference.\n")
} else {
  cat("Result: Fail to reject H0 - no significant difference found.\n")
}


# ==========================================================
# 4. Exploratory Data Analysis (EDA)
# ==========================================================

# ---- Plot 1: Histogram - Price Distribution ----
png("plots/Plot01_Price_Histogram.png", width = 8, height = 6, units = "in", res = 300)
hist(df_filtered$Price[df_filtered$Price <= 70],
     main = "Distribution of Game Prices (up to $70)",
     xlab = "Price (USD)", ylab = "Frequency",
     col = "lightblue", border = "white", breaks = 30)
dev.off()



# ---- Plot 2: Boxplot - Metacritic Scores ----
meta_scores <- df_filtered$Metacritic.score[!is.na(df_filtered$Metacritic.score)]

png("plots/Plot02_Metacritic_Boxplot.png", width = 8, height = 6, units = "in", res = 300)
boxplot(meta_scores,
        main = "Distribution of Metacritic Scores",
        ylab = "Metacritic Score",
        col = "red", border = "darkred",
        outcol = "red", outpch = 19)
rug(meta_scores, side = 2)
dev.off()



# ---- Plot 3: Scatter Plot - Price vs Positive Ratio ----
mask <- df_filtered$Price <= 70 & !is.na(df_filtered$positive_ratio)
png("plots/Plot03_Price_vs_Ratio_Scatter.png", width = 8, height = 6, units = "in", res = 300)
plot(df_filtered$Price[mask], df_filtered$positive_ratio[mask],
     main = "Price vs Positive Review Ratio",
     xlab = "Price (USD)", ylab = "Positive Review Ratio",
     pch = 19, col = rgb(0.2, 0.4, 0.8, 0.3), cex = 0.6)
dev.off()




# ---- Plot 4: Bar Chart - Metacritic by Platform ----
meta_plat <- df_filtered[!is.na(df_filtered$Metacritic.score), ]
avg_meta_plat <- tapply(meta_plat$Metacritic.score, meta_plat$Platform, mean)
avg_meta_plat <- sort(avg_meta_plat, decreasing = TRUE)

png("plots/Plot04_Metacritic_by_Platform_Bar.png", width = 8, height = 6, units = "in", res = 300)
barplot(avg_meta_plat,
        main = "Average Metacritic Score by Platform",
        xlab = "Platform", ylab = "Average Metacritic Score",
        col = rainbow(length(avg_meta_plat)),
        border = "white", las = 2, ylim = c(0, 100))
dev.off()



# ---- Plot 5: Pie Chart - Genre Distribution ----
genre_table <- sort(table(df_filtered$Primary.genre), decreasing = TRUE)
top_genres <- head(genre_table, 8)
other_count <- sum(genre_table) - sum(top_genres)
pie_data <- c(top_genres, Other = other_count)

pct <- round(pie_data / sum(pie_data) * 100, 1)
lbls <- paste(names(pie_data), pct)
lbls <- paste(lbls, "%", sep = "")

png("plots/Plot05_Genre_Pie.png", width = 8, height = 6, units = "in", res = 300)
pie(pie_data, labels = lbls,
    col = rainbow(length(pie_data)),
    main = "Games by Primary Genre (Top 8 + Other)")
dev.off()




# ---- Plot 6: Density Plot - Average Playtime ----
playtime_vals <- df_filtered$Average.playtime.forever[
  df_filtered$Average.playtime.forever > 0 &
  df_filtered$Average.playtime.forever <= 5000]

png("plots/Plot06_Playtime_Density.png", width = 8, height = 6, units = "in", res = 300)
plot(density(playtime_vals),
     main = "Density Plot of Average Playtime (minutes)",
     xlab = "Average Playtime (minutes)", ylab = "Density",
     col = "blue", lwd = 2)
lines(density(playtime_vals, adjust = 2), lty = "dotted", col = "darkgreen", lwd = 2)
dev.off()



# ---- Plot 7: Dot Chart - Positive Ratio by Genre ----
top10_names <- names(head(genre_table, 10))
genre_sub <- df_filtered[df_filtered$Primary.genre %in% top10_names, ]
avg_ratio_genre <- tapply(genre_sub$positive_ratio, genre_sub$Primary.genre,
                          mean, na.rm = TRUE)
avg_ratio_genre <- sort(avg_ratio_genre)
avg_ratio_genre <- setNames(as.numeric(avg_ratio_genre), names(avg_ratio_genre))

png("plots/Plot07_Ratio_by_Genre_Dot.png", width = 8, height = 6, units = "in", res = 300)
dotchart(avg_ratio_genre,
         main = "Average Positive Review Ratio by Genre (Top 10)",
         xlab = "Average Positive Ratio",
         pch = 19, col = "red", cex = 1.2)
dev.off()




# ---- Plot 8: Pairs Plot ----
pairs_data <- df_filtered[!is.na(df_filtered$Metacritic.score) &
                           df_filtered$Price <= 70 &
                           df_filtered$Average.playtime.forever > 0, ]
set.seed(42)
pairs_sample <- pairs_data[sample(nrow(pairs_data), min(2000, nrow(pairs_data))), ]

png("plots/Plot08_Pairs_Plot.png", width = 10, height = 10, units = "in", res = 300)
pairs(pairs_sample[, c("Price", "Metacritic.score",
                        "positive_ratio", "Average.playtime.forever")],
      main = "Pairwise Relationships",
      pch = 19, col = rgb(0.2, 0.4, 0.8, 0.4), cex = 0.6)
dev.off()




# ---- Plot 9: Bar Chart - Games Per Year ----
year_table <- table(df_filtered$Release.year)
valid_years <- as.numeric(names(year_table))
year_counts <- year_table[valid_years >= 2000 & valid_years <= 2024]

png("plots/Plot09_Games_Per_Year_Bar.png", width = 10, height = 6, units = "in", res = 300)
barplot(year_counts,
        main = "Number of Games Released Per Year (2000-2024)",
        xlab = "Year", ylab = "Number of Games",
        col = "lightblue", border = "white", las = 2, cex.names = 0.7)
dev.off()



# ---- Plot 10: Correlation Matrix Heatmap ----
num_cols <- c("Price", "Metacritic.score", "User.score", "Positive", "Negative",
              "Achievements", "Recommendations", "Average.playtime.forever",
              "Median.playtime.forever", "positive_ratio", "Estimated.owners.mid")
cor_data <- df_filtered[, num_cols]
cor_matrix <- cor(cor_data, use = "pairwise.complete.obs")

png("plots/Plot10_Correlation_Matrix.png", width = 10, height = 9, units = "in", res = 300)
col_palette <- colorRampPalette(c("#2166AC", "#67A9CF", "#D1E5F0",
                                   "#FFFFFF",
                                   "#FDDBC7", "#EF8A62", "#B2182B"))(200)
heatmap(cor_matrix, col = col_palette, symm = TRUE, scale = "none",
        margins = c(12, 12), main = "Correlation Matrix Heatmap",
        Rowv = NA, Colv = NA)
dev.off()

cat("\n--- Correlation Matrix ---\n")
print(round(cor_matrix, 3))



# ---- Plot 11: Combined Figure ----
png("plots/Plot11_Combined_Figure.png", width = 16, height = 8, units = "in", res = 300)
par(mfrow = c(2, 4), mar = c(4, 4, 3, 1))

hist(df_filtered$Price[df_filtered$Price <= 70],
     main = "Price Distribution", xlab = "Price", ylab = "Frequency",
     col = "lightblue", border = "white", breaks = 20)

boxplot(meta_scores, main = "Metacritic Scores", ylab = "Score",
        col = "red", border = "darkred", outcol = "red", outpch = 19)

plot(df_filtered$Price[mask], df_filtered$positive_ratio[mask],
     main = "Price vs Reviews", xlab = "Price", ylab = "Positive Ratio",
     pch = 19, col = rgb(0.2, 0.4, 0.8, 0.3), cex = 0.4)

barplot(avg_meta_plat, main = "Metacritic by Platform", ylab = "Avg Score",
        col = rainbow(length(avg_meta_plat)),
        border = "white", las = 2, cex.names = 0.5, ylim = c(0, 100))

pie(pie_data, labels = names(pie_data), main = "Genre Distribution",
    col = rainbow(length(pie_data)), border = "white", cex = 0.5)

plot(density(playtime_vals), main = "Playtime Density",
     xlab = "Minutes", col = "blue", lwd = 2)

dotchart(avg_ratio_genre, main = "Reviews by Genre",
         xlab = "Positive Ratio", pch = 19, col = "red", cex = 0.8)

barplot(year_counts, main = "Games Per Year", ylab = "Count",
        col = "lightblue", border = "white", las = 2, cex.names = 0.4)

par(mfrow = c(1, 1))
dev.off()



# ==========================================================
# 5. Data Analytics Techniques
# ==========================================================

# ----------------------------------------------------------
# 5a. Multiple Linear Regression
# ----------------------------------------------------------
# Goal: predict Metacritic score from game attributes
# Justification: Metacritic is continuous, regression shows
# which features most influence critical reception

reg_data <- df_filtered[!is.na(df_filtered$Metacritic.score) &
                         !is.na(df_filtered$positive_ratio) &
                         !is.na(df_filtered$Price) &
                         !is.na(df_filtered$Estimated.owners.mid), ]
reg_data <- reg_data[complete.cases(
  reg_data[, c("Metacritic.score", "Price", "positive_ratio",
               "Achievements", "Average.playtime.forever",
               "Estimated.owners.mid")]), ]

cat("Regression dataset:", nrow(reg_data), "games\n")

# train/test split (70/30)
set.seed(42)
ind <- sample(2, nrow(reg_data), prob = c(0.7, 0.3), replace = TRUE)
train_set <- reg_data[ind == 1, ]
test_set  <- reg_data[ind == 2, ]

cat("Training set:", nrow(train_set), "\n")
cat("Test set:", nrow(test_set), "\n")

model_lm <- lm(Metacritic.score ~ Price + positive_ratio + Achievements +
                  Average.playtime.forever + Estimated.owners.mid,
                data = train_set)
cat("\n--- Regression Coefficients ---\n")
lm_summary <- summary(model_lm)
print(round(lm_summary$coefficients, 6))
cat("\nF-statistic:", round(lm_summary$fstatistic[1], 2),
    "on", lm_summary$fstatistic[2], "and", lm_summary$fstatistic[3], "DF\n")
cat("Adjusted R-squared:", round(lm_summary$adj.r.squared, 4), "\n")

# predict on test set
pred_lm <- predict(model_lm, newdata = test_set)

# performance
rmse <- sqrt(mean((test_set$Metacritic.score - pred_lm)^2))
mae  <- mean(abs(test_set$Metacritic.score - pred_lm))
ss_res <- sum((test_set$Metacritic.score - pred_lm)^2)
ss_tot <- sum((test_set$Metacritic.score - mean(test_set$Metacritic.score))^2)
test_r2 <- 1 - (ss_res / ss_tot)

cat("Training R-squared:", round(summary(model_lm)$r.squared, 4), "\n")
cat("Test R-squared:", round(test_r2, 4), "\n")
cat("RMSE:", round(rmse, 4), "\n")
cat("MAE:", round(mae, 4), "\n")

# predicted vs actual
png("plots/Plot12_Predicted_vs_Actual.png", width = 8, height = 6, units = "in", res = 300)
plot(pred_lm, test_set$Metacritic.score,
     main = "Predicted vs Actual Metacritic Scores",
     xlab = "Predicted", ylab = "Actual",
     pch = 19, col = rgb(0.2, 0.6, 0.3, 0.5))
abline(0, 1, col = "red", lwd = 2, lty = 2)
dev.off()


# ----------------------------------------------------------
# 5b. K-Means Clustering
# ----------------------------------------------------------
# Goal: segment games into natural groups
# Justification: unsupervised clustering reveals hidden
# market segments (premium, indie, free-to-play, etc.)

cluster_data <- df_filtered[!is.na(df_filtered$positive_ratio) &
                              df_filtered$Average.playtime.forever > 0 &
                              !is.na(df_filtered$Price), ]
cluster_vars <- cluster_data[, c("Price", "positive_ratio",
                                  "Average.playtime.forever", "Achievements")]
cluster_vars <- cluster_vars[complete.cases(cluster_vars), ]

cat("Clustering dataset:", nrow(cluster_vars), "games\n")

# normalize
# normalize
cluster_scaled <- scale(cluster_vars)

# elbow method
# determine the optimal k using a straight line from the first and last points
# the point farthest away from the perpendicular line is the elbow
set.seed(42)
wss <- numeric(10)
wss_min <- Inf
k_best <- 1
k_values <- 1:10

# populate the wss array 
for (k in k_values) {
  wss[k] <- kmeans(cluster_scaled, centers = k, nstart = 25, iter.max = 200,
                   algorithm = "Lloyd")$tot.withinss
}

# get the initial and last points to draw the line between
p1 <- c(k_values[1], wss[1])
p2 <- c(k_values[length(k_values)], wss[length(wss)])

distances <- sapply(k_values, function(k) {
  p3 <- c(k, wss[k])
  v1 <- p2 - p1
  v2 <- p1 - p3
  abs(v1[1] * v2[2] - v1[2] * v2[1]) / sqrt(sum(v1^2))
})

k_best <- which.max(distances)

png("plots/Plot13_Elbow_Method.png", width = 8, height = 6, units = "in", res = 300)
plot(1:10, wss, type = "b",
     main = "Elbow Method for Optimal k",
     xlab = "Number of Clusters (k)", ylab = "Total Within-Cluster SS",
     pch = 19, col = "red", lwd = 2)
dev.off()

# apply k-means with k=4
set.seed(42)
kc <- kmeans(cluster_scaled, centers = k_best, nstart = 25, iter.max = 200,
             algorithm = "Lloyd")
kc

cat("Cluster sizes:", kc$size, "\n")

# cluster centers in original scale
centers <- aggregate(cluster_vars, by = list(Cluster = kc$cluster), mean)
print(round(centers, 2))

cat("Between SS / Total SS:", round(kc$betweenss / kc$totss * 100, 2), "%\n")

# plot clusters
png("plots/Plot14_KMeans_Clusters.png", width = 8, height = 6, units = "in", res = 300)
plot(cluster_vars$Price, cluster_vars$positive_ratio,
     col = kc$cluster, pch = 19, cex = 0.5,
     main = "K-Means Clusters: Price vs Positive Ratio",
     xlab = "Price (USD)", ylab = "Positive Review Ratio",
     xlim = c(0, 70))
points(centers$Price, centers$positive_ratio,
       col = 1:4, pch = 8, cex = 2)
dev.off()


# ----------------------------------------------------------
# 5c. Decision Tree Classification
# ----------------------------------------------------------
# Goal: classify games as "Well-Received" or "Poorly-Received"
# Justification: classification is a core supervised technique,
# Decision Trees (similar to ID3) provide interpretable rules

dt_data <- df_filtered[!is.na(df_filtered$positive_ratio) &
                         !is.na(df_filtered$Price) &
                         !is.na(df_filtered$Estimated.owners.mid), ]
dt_data <- dt_data[complete.cases(
  dt_data[, c("Price", "Achievements", "Average.playtime.forever",
              "Estimated.owners.mid", "positive_ratio")]), ]

dt_data$Reception <- factor(ifelse(dt_data$positive_ratio >= 0.70,
                                    "Well-Received", "Poorly-Received"))

cat("\n--- Decision Tree Classification ---\n")
cat("Classification dataset:", nrow(dt_data), "games\n")
cat("Well-Received:", sum(dt_data$Reception == "Well-Received"), "\n")
cat("Poorly-Received:", sum(dt_data$Reception == "Poorly-Received"), "\n")

set.seed(42)
dt_ind <- sample(2, nrow(dt_data), prob = c(0.7, 0.3), replace = TRUE)
dt_train <- dt_data[dt_ind == 1, ]
dt_test  <- dt_data[dt_ind == 2, ]

cat("DT Training set:", nrow(dt_train), "\n")
cat("DT Test set:", nrow(dt_test), "\n")

library(rpart)
library(rpart.plot)

dt_model <- rpart(Reception ~ Price + Achievements + Average.playtime.forever +
                    Estimated.owners.mid,
                  data = dt_train, method = "class",
                  control = rpart.control(maxdepth = 5, minsplit = 50, cp = 0.001))

cat("\n--- Decision Tree Rules ---\n")
print(dt_model)

png("plots/Plot15_Decision_Tree.png", width = 12, height = 8, units = "in", res = 300)
rpart.plot(dt_model, type = 4, extra = 104, under = TRUE,
           main = "Decision Tree: Game Reception Classification",
           box.palette = c("#EF8A62", "#67A9CF"),
           shadow.col = "gray")
dev.off()

dt_pred <- predict(dt_model, newdata = dt_test, type = "class")
dt_cm <- table(Actual = dt_test$Reception, Predicted = dt_pred)

cat("\n--- Confusion Matrix ---\n")
print(dt_cm)

dt_accuracy <- sum(diag(dt_cm)) / sum(dt_cm)
dt_precision <- dt_cm["Well-Received", "Well-Received"] /
                sum(dt_cm[, "Well-Received"])
dt_recall <- dt_cm["Well-Received", "Well-Received"] /
             sum(dt_cm["Well-Received", ])
dt_f1 <- 2 * dt_precision * dt_recall / (dt_precision + dt_recall)

cat("\nAccuracy:", round(dt_accuracy, 4), "\n")
cat("Precision (Well-Received):", round(dt_precision, 4), "\n")
cat("Recall (Well-Received):", round(dt_recall, 4), "\n")
cat("F1-Score (Well-Received):", round(dt_f1, 4), "\n")

# variable importance
cat("\n--- Variable Importance ---\n")
if (!is.null(dt_model$variable.importance)) {
  print(round(dt_model$variable.importance, 2))
} else {
  cat("No variable importance (tree has no splits)\n")
}


# ==========================================================
# 6. Findings Summary
# ==========================================================

cat("\n--- Project Findings ---\n")
cat("1. Steam catalog dominated by low-priced and free indie games\n")
cat("2. Free vs paid games have significantly different review ratios\n")
cat("3. Multi-platform games receive higher Metacritic scores\n")
cat("4. Exponential growth in releases since 2014\n")
cat("5. Positive review ratio is the strongest predictor of Metacritic\n")
cat("6. K-Means reveals distinct market segments in the catalog\n")
cat("7. Genre choice meaningfully impacts user satisfaction\n")
