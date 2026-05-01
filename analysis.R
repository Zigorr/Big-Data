
# ==========================================================
# Big Data Analytics Project - Steam Games Dataset
# ==========================================================


# ==========================================================
# 1. Data Loading and Inspection
# ==========================================================

data <- read.csv("Dataset/games.csv", stringsAsFactors = FALSE, na.strings = "")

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

# metacritic 0 means unrated, treat as NA
df$Metacritic.score[df$Metacritic.score == 0] <- NA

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
t_result

if (t_result$p.value < 0.05) {
  cat("Result: Reject H0 - there IS a significant difference.\n")
} else {
  cat("Result: Fail to reject H0 - no significant difference found.\n")
}


# ==========================================================
# 4. Exploratory Data Analysis (EDA)
# ==========================================================

# ---- Plot 1: Histogram - Price Distribution ----

hist(df_filtered$Price[df_filtered$Price <= 70],
     main = "Distribution of Game Prices (up to $70)",
     xlab = "Price (USD)", ylab = "Frequency",
     col = "lightblue", border = "white", breaks = 30)

# Observation: heavily right-skewed, most games priced under $20,
# large concentration of free-to-play titles


# ---- Plot 2: Boxplot - Metacritic Scores ----

meta_scores <- df_filtered$Metacritic.score[!is.na(df_filtered$Metacritic.score)]

boxplot(meta_scores,
        main = "Distribution of Metacritic Scores",
        ylab = "Metacritic Score",
        col = "red", border = "darkred",
        outcol = "red", outpch = 19)
rug(meta_scores, side = 2)

# Observation: roughly normal around 70-75, outliers on the low end
# represent critically panned games, IQR between 60-80


# ---- Plot 3: Scatter Plot - Price vs Positive Ratio ----

mask <- df_filtered$Price <= 70 & !is.na(df_filtered$positive_ratio)
plot(df_filtered$Price[mask], df_filtered$positive_ratio[mask],
     main = "Price vs Positive Review Ratio",
     xlab = "Price (USD)", ylab = "Positive Review Ratio",
     pch = 19, col = rgb(0.2, 0.4, 0.8, 0.3), cex = 0.6)

# Observation: no strong linear relationship, games at all price
# points get both good and bad reviews, cheap games show more variance


# ---- Plot 4: Bar Chart - Metacritic by Platform ----

meta_plat <- df_filtered[!is.na(df_filtered$Metacritic.score), ]
avg_meta_plat <- tapply(meta_plat$Metacritic.score, meta_plat$Platform, mean)
avg_meta_plat <- sort(avg_meta_plat, decreasing = TRUE)

barplot(avg_meta_plat,
        main = "Average Metacritic Score by Platform",
        xlab = "Platform", ylab = "Average Metacritic Score",
        col = rainbow(length(avg_meta_plat)),
        border = "white", las = 2, ylim = c(0, 100))

# Observation: multi-platform games (Win+Mac+Linux) have higher
# Metacritic scores on average, suggests quality studios invest
# in broader platform support


# ---- Plot 5: Pie Chart - Genre Distribution ----

genre_table <- sort(table(df_filtered$Primary.genre), decreasing = TRUE)
top_genres <- head(genre_table, 8)
other_count <- sum(genre_table) - sum(top_genres)
pie_data <- c(top_genres, Other = other_count)

pct <- round(pie_data / sum(pie_data) * 100, 1)
lbls <- paste(names(pie_data), pct)
lbls <- paste(lbls, "%", sep = "")

pie(pie_data, labels = lbls,
    col = rainbow(length(pie_data)),
    main = "Games by Primary Genre (Top 8 + Other)")

# Observation: Indie and Action dominate the catalog,
# Casual and Adventure also hold large shares


# ---- Plot 6: Density Plot - Average Playtime ----

playtime_vals <- df_filtered$Average.playtime.forever[
  df_filtered$Average.playtime.forever > 0 &
  df_filtered$Average.playtime.forever <= 5000]

plot(density(playtime_vals),
     main = "Density Plot of Average Playtime (minutes)",
     xlab = "Average Playtime (minutes)", ylab = "Density",
     col = "blue", lwd = 2)
lines(density(playtime_vals, adjust = 2), lty = "dotted", col = "darkgreen", lwd = 2)

# Observation: extremely right-skewed, most games have low playtime,
# long tail from multiplayer/sandbox games with thousands of minutes


# ---- Plot 7: Dot Chart - Positive Ratio by Genre ----

top10_names <- names(head(genre_table, 10))
genre_sub <- df_filtered[df_filtered$Primary.genre %in% top10_names, ]
avg_ratio_genre <- tapply(genre_sub$positive_ratio, genre_sub$Primary.genre,
                          mean, na.rm = TRUE)
avg_ratio_genre <- sort(avg_ratio_genre)

dotchart(avg_ratio_genre,
         main = "Average Positive Review Ratio by Genre (Top 10)",
         xlab = "Average Positive Ratio",
         pch = 19, col = "red", cex = 1.2)

# Observation: genres have varying satisfaction levels,
# some consistently earn higher positive ratios than others


# ---- Plot 8: Pairs Plot ----

pairs_data <- df_filtered[!is.na(df_filtered$Metacritic.score) &
                           df_filtered$Price <= 70 &
                           df_filtered$Average.playtime.forever > 0, ]
set.seed(42)
pairs_sample <- pairs_data[sample(nrow(pairs_data), min(2000, nrow(pairs_data))), ]

pairs(pairs_sample[, c("Price", "Metacritic.score",
                        "positive_ratio", "Average.playtime.forever")],
      main = "Pairwise Relationships",
      pch = 19, col = rgb(0.2, 0.4, 0.8, 0.4), cex = 0.6)

# Observation: Metacritic and positive_ratio show moderate positive
# correlation, price has weak relationships with other variables


# ---- Plot 9: Bar Chart - Games Per Year ----

year_table <- table(df_filtered$Release.year)
valid_years <- as.numeric(names(year_table))
year_counts <- year_table[valid_years >= 2000 & valid_years <= 2024]

barplot(year_counts,
        main = "Number of Games Released Per Year (2000-2024)",
        xlab = "Year", ylab = "Number of Games",
        col = "lightblue", border = "white", las = 2, cex.names = 0.7)

# Observation: exponential increase after 2014 when Valve opened
# Steam to more developers via Steam Direct


# ---- Plot 10: Combined Figure ----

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

# Combined view: Steam is dominated by cheap indie games, the platform
# grew explosively post-2014, user reception is positive but variable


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

# train/test split (70/30) - lab 8 style
set.seed(42)
ind <- sample(2, nrow(reg_data), prob = c(0.7, 0.3), replace = TRUE)
train_set <- reg_data[ind == 1, ]
test_set  <- reg_data[ind == 2, ]

cat("Training set:", nrow(train_set), "\n")
cat("Test set:", nrow(test_set), "\n")

model_lm <- lm(Metacritic.score ~ Price + positive_ratio + Achievements +
                  Average.playtime.forever + Estimated.owners.mid,
                data = train_set)
summary(model_lm)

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
plot(pred_lm, test_set$Metacritic.score,
     main = "Predicted vs Actual Metacritic Scores",
     xlab = "Predicted", ylab = "Actual",
     pch = 19, col = rgb(0.2, 0.6, 0.3, 0.5))
abline(0, 1, col = "red", lwd = 2, lty = 2)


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
cluster_scaled <- scale(cluster_vars)

# elbow method
set.seed(42)
wss <- numeric(10)
for (k in 1:10) {
  wss[k] <- kmeans(cluster_scaled, centers = k, nstart = 25, iter.max = 100)$tot.withinss
}
plot(1:10, wss, type = "b",
     main = "Elbow Method for Optimal k",
     xlab = "Number of Clusters (k)", ylab = "Total Within-Cluster SS",
     pch = 19, col = "red", lwd = 2)

# apply k-means with k=4
set.seed(42)
kc <- kmeans(cluster_scaled, centers = 4, nstart = 25, iter.max = 100)
kc

cat("Cluster sizes:", kc$size, "\n")

# cluster centers in original scale
centers <- aggregate(cluster_vars, by = list(Cluster = kc$cluster), mean)
print(round(centers, 2))

cat("Between SS / Total SS:", round(kc$betweenss / kc$totss * 100, 2), "%\n")

# plot clusters
plot(cluster_vars$Price, cluster_vars$positive_ratio,
     col = kc$cluster, pch = 19, cex = 0.5,
     main = "K-Means Clusters: Price vs Positive Ratio",
     xlab = "Price (USD)", ylab = "Positive Review Ratio",
     xlim = c(0, 70))
points(centers$Price, centers$positive_ratio,
       col = 1:4, pch = 8, cex = 2)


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
