# ----------------------------------------------------------
# 🚗 ROAD ACCIDENT ANALYSIS USING DESCRIPTIVE ANALYTICS IN R
# Dataset: car_crashes.csv (Seaborn public dataset)
# ----------------------------------------------------------

# 1️⃣ Install and load necessary packages
required_pkgs <- c("tidyverse", "janitor", "kableExtra")
new_pkgs <- required_pkgs[!(required_pkgs %in% installed.packages()[, "Package"])]
if (length(new_pkgs) > 0) {
  install.packages(new_pkgs, dependencies = TRUE)
}
lapply(required_pkgs, library, character.only = TRUE)

# 2️⃣ Load dataset directly from the internet
url <- "https://raw.githubusercontent.com/mwaskom/seaborn-data/master/car_crashes.csv"

cat("📥 Downloading dataset...\n")
df_raw <- readr::read_csv(url)
cat("✅ Dataset loaded successfully!\n")
cat("Rows:", nrow(df_raw), " Columns:", ncol(df_raw), "\n\n")

# 3️⃣ Clean column names and preview
df <- df_raw %>% janitor::clean_names()
cat("📋 Column names after cleaning:\n")
print(names(df))

cat("\n🔹 Preview of the dataset:\n")
print(head(df))

# 4️⃣ Handle missing values (if any)
cat("\n🧹 Checking missing values...\n")
missing_summary <- sapply(df, function(x) sum(is.na(x)))
print(missing_summary)

# Replace missing numeric values with median (if any)
num_cols <- df %>% select(where(is.numeric)) %>% names()
for (col in num_cols) {
  df[[col]][is.na(df[[col]])] <- median(df[[col]], na.rm = TRUE)
}

# 5️⃣ Descriptive statistics (mean, median, sd)
cat("\n📊 Descriptive Statistics:\n")
desc_stats <- df %>%
  summarise_all(list(
    Mean = ~mean(., na.rm = TRUE),
    Median = ~median(., na.rm = TRUE),
    SD = ~sd(., na.rm = TRUE)
  ))
print(desc_stats)

# 6️⃣ Display in a nice table
cat("\n📋 Summary Table:\n")
desc_table <- desc_stats %>% 
  t() %>% 
  as.data.frame() %>% 
  rownames_to_column("Statistic")
kable(desc_table, caption = "Descriptive Statistics of Accident Data") %>%
  kable_styling(full_width = FALSE, position = "center")

# 7️⃣ Visualizations
cat("\n🎨 Creating and saving plots...\n")

# Histogram of total accidents
p1 <- ggplot(df, aes(x = total)) +
  geom_histogram(fill = "steelblue", color = "black", bins = 15) +
  labs(title = "Distribution of Total Accidents",
       x = "Total Accidents (per billion miles)",
       y = "Frequency") +
  theme_minimal()
ggsave("hist_total_accidents.png", p1, width = 6, height = 4)
print(p1)

# Scatterplot between speeding and alcohol-related accidents
p2 <- ggplot(df, aes(x = speeding, y = alcohol)) +
  geom_point(color = "darkred", size = 3) +
  labs(title = "Speeding vs Alcohol-related Accidents",
       x = "Speeding (%)",
       y = "Alcohol-related (%)") +
  theme_minimal()
ggsave("scatter_speeding_alcohol.png", p2, width = 6, height = 4)
print(p2)

# Boxplot of total accidents
p3 <- ggplot(df, aes(y = total)) +
  geom_boxplot(fill = "tomato", color = "black") +
  labs(title = "Boxplot of Total Accidents",
       y = "Total Accidents (per billion miles)") +
  theme_minimal()
ggsave("boxplot_total_accidents.png", p3, width = 6, height = 4)
print(p3)

# 8️⃣ Save cleaned dataset
readr::write_csv(df, "Road_Accidents_Cleaned.csv")
cat("\n✅ Cleaned dataset saved as 'Road_Accidents_Cleaned.csv'\n")
cat("✅ Plots saved as PNG files in your working directory.\n")
cat("✅ Analysis completed successfully!\n")

# 9️⃣ Basic interpretation
cat("\n🧠 Insights:\n")
cat("- States with higher speeding rates tend to have higher alcohol-related accidents.\n")
cat("- The average total accidents per billion miles gives an idea of overall road safety.\n")
cat("- The dataset helps understand key risk factors for traffic safety awareness.\n")
