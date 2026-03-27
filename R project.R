# Embedded sample data (replace with your actual data if needed)
State <- c("TamilNadu", "Karnataka", "Kerala", "AndraPradesh", "Telengana")
Population <- c(1000000, 2000000, 1500000, 1200000, 1800000)
Life_Expectancy <- c(70, 72, 68, 71, 69)
IMR <- c(30, 25, 40, 35, 32)
MMR <- c(150, 140, 160, 145, 155)
Beds_per_1000 <- c(1.5, 2.0, 1.2, 1.8, 1.6)
Health_Expenditure <- c(50000000, 90000000, 60000000, 55000000, 70000000)
Institutional_Deliveries <- c(85, 90, 80, 88, 83)

combined_data <- data.frame(State, Population, Life_Expectancy, IMR, MMR, Beds_per_1000, Health_Expenditure, Institutional_Deliveries, stringsAsFactors = FALSE)

# Derived metrics
combined_data$Exp_per_Capita <- combined_data$Health_Expenditure / combined_data$Population
combined_data$Efficiency_Index <- (combined_data$Life_Expectancy + combined_data$Institutional_Deliveries) / combined_data$Exp_per_Capita

calculate_efficiency <- function(df) {
  df$Health_Efficiency <- (df$Life_Expectancy * (100 - df$IMR) * (100 - df$MMR)) / df$Health_Expenditure
  return(df)
}

combined_data <- calculate_efficiency(combined_data)

# --- Table Functions ---

# 1. Summary statistics table (print summary for key variables)
show_summary_stats <- function(df) {
  vars <- c("Life_Expectancy", "IMR", "MMR", "Beds_per_1000", "Exp_per_Capita", "Efficiency_Index", "Health_Efficiency")
  cat("Summary Statistics:\n")
  for (v in vars) {
    cat("\n---", v, "---\n")
    print(summary(df[[v]]))
  }
}

# 2. Table of top N states by a variable
top_n_states <- function(df, var_name, n = 5) {
  ranked <- df[order(-df[[var_name]]), c("State", var_name)]
  head(ranked, n)
}

# 3. Table of bottom N states by a variable
bottom_n_states <- function(df, var_name, n = 5) {
  ranked <- df[order(df[[var_name]]), c("State", var_name)]
  head(ranked, n)
}

# 4. Full data table with all metrics, rounded for neat display
show_full_data_table <- function(df) {
  df_display <- df
  numeric_vars <- sapply(df_display, is.numeric)
  df_display[, numeric_vars] <- round(df_display[, numeric_vars], 2)
  print(df_display)
}

# 5. Table of states with below median efficiency index
underperforming_states <- function(df) {
  median_eff <- median(df$Efficiency_Index, na.rm = TRUE)
  subset(df, Efficiency_Index < median_eff)[, c("State", "Efficiency_Index")]
}

# --- Plot Functions (from before, included here for completeness) ---

plot_life_expectancy_line <- function(df) {
  plot(df$Life_Expectancy, type = "o", xaxt = "n",
       main = "Life Expectancy Trend Across States",
       xlab = "States", ylab = "Life Expectancy (years)",
       col = "darkgreen", lwd = 2)
  axis(1, at = 1:nrow(df), labels = df$State, las = 2)
}

plot_stacked_mortality <- function(df) {
  mortality <- rbind(df$IMR, df$MMR)
  colnames(mortality) <- df$State
  barplot(mortality, beside = FALSE, col = c("red", "orange"),
          main = "Stacked Infant and Maternal Mortality Rates",
          legend.text = c("IMR", "MMR"), las = 2, ylim = c(0, max(mortality) * 1.3))
}

plot_bubble_life_exp <- function(df) {
  sizes <- sqrt(df$Population) / 1000
  plot(df$Exp_per_Capita, df$Life_Expectancy,
       pch = 21, bg = "blue", cex = sizes,
       main = "Life Expectancy vs Expenditure (Bubble size = Population)",
       xlab = "Expenditure per Capita", ylab = "Life Expectancy")
  text(df$Exp_per_Capita, df$Life_Expectancy, labels = df$State, pos = 3, cex = 0.7)
}

plot_corr_heatmap <- function(df) {
  vars <- c("Life_Expectancy", "IMR", "MMR", "Beds_per_1000", "Exp_per_Capita", "Efficiency_Index")
  cor_mat <- cor(df[vars], use = "complete.obs")
  image(1:ncol(cor_mat), 1:nrow(cor_mat), t(cor_mat)[, nrow(cor_mat):1],
        col = heat.colors(20), axes = FALSE, main = "Correlation Heatmap")
  axis(1, at = 1:ncol(cor_mat), labels = vars, las = 2)
  axis(2, at = 1:nrow(cor_mat), labels = rev(vars), las = 2)
  for(i in 1:nrow(cor_mat)) {
    for(j in 1:ncol(cor_mat)) {
      text(j, nrow(cor_mat) - i + 1, round(cor_mat[i, j], 2))
    }
  }
}

plot_histograms_imr_mmr <- function(df) {
  par(mfrow = c(1, 2))
  hist(df$IMR, col = "red", main = "Histogram of IMR",
       xlab = "Infant Mortality Rate", breaks = 5)
  hist(df$MMR, col = "orange", main = "Histogram of MMR",
       xlab = "Maternal Mortality Rate", breaks = 5)
  par(mfrow = c(1, 1))
}

plot_dot_expenditure <- function(df) {
  dotchart(df$Exp_per_Capita, labels = df$State,
           main = "Dot Chart of Health Expenditure per Capita",
           xlab = "Expenditure per Capita", pch = 19, col = "blue")
}

plot_box_life_efficiency <- function(df) {
  data_to_plot <- data.frame(Life_Expectancy = df$Life_Expectancy,
                             Efficiency_Index = df$Efficiency_Index)
  boxplot(data_to_plot, main = "Boxplot of Life Expectancy and Efficiency Index",
          col = c("lightgreen", "lightblue"))
}

plot_kmeans_simple <- function(df) {
  set.seed(100)
  vars <- df[, c("Beds_per_1000", "Exp_per_Capita")]
  km <- kmeans(scale(vars), centers = 3)
  plot(vars, col = km$cluster, pch = 19,
       main = "K-means Clustering on Beds per 1000 and Expenditure",
       xlab = "Beds per 1000", ylab = "Expenditure per Capita")
  text(vars, labels = df$State, pos = 3, cex = 0.7)
}

# --- Example calls ---

# Show summary statistics
show_summary_stats(combined_data)

# Show top 3 states by Life Expectancy
cat("\nTop 3 states by Life Expectancy:\n")
print(top_n_states(combined_data, "Life_Expectancy", 3))

# Show bottom 3 states by IMR
cat("\nBottom 3 states by Infant Mortality Rate (IMR):\n")
print(bottom_n_states(combined_data, "IMR", 3))

# Show underperforming states by Efficiency Index
cat("\nUnderperforming states (Efficiency Index below median):\n")
print(underperforming_states(combined_data))

# Show full data table
cat("\nFull Data Table:\n")
show_full_data_table(combined_data)

# Plot graphs
plot_life_expectancy_line(combined_data)
plot_stacked_mortality(combined_data)
plot_bubble_life_exp(combined_data)
plot_corr_heatmap(combined_data)
plot_histograms_imr_mmr(combined_data)
plot_dot_expenditure(combined_data)
plot_box_life_efficiency(combined_data)
plot_kmeans_simple(combined_data)
