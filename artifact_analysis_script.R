
# R script for statistical analysis of artifact data

# Load necessary libraries
# install.packages("dplyr") # Uncomment and run if not installed
# install.packages("ggplot2") # Uncomment and run if not installed
library(dplyr)
library(ggplot2)

# --- Configuration ---
# Define the path to your CSV data file
data_file <- "artifact_data.csv"

# --- Data Loading ---
# Check if the data file exists
if (!file.exists(data_file)) {
  stop(paste("Error: Data file not found at", data_file))
}

# Load the artifact data from a CSV file
artifact_data <- read.csv(data_file)

# Display the structure of the data
print("Data Structure:")
str(artifact_data)

# Display the first few rows of the data
print("First 5 rows of data:")
head(artifact_data)

# --- Descriptive Statistics ---
print("Descriptive Statistics for numerical columns:")
summary(artifact_data)

# Calculate mean and standard deviation for 'Depth (cm)' and 'Date (BP)'
if ("Depth..cm." %in% names(artifact_data)) {
  cat("\nMean Depth (cm):", mean(artifact_data$Depth..cm., na.rm = TRUE), "\n")
  cat("SD Depth (cm):", sd(artifact_data$Depth..cm., na.rm = TRUE), "\n")
}

if ("Date..BP." %in% names(artifact_data)) {
  cat("\nMean Date (BP):", mean(artifact_data$Date..BP., na.rm = TRUE), "\n")
  cat("SD Date (BP):", sd(artifact_data$Date..BP., na.rm = TRUE), "\n")
}

# Count artifacts by material type
if ("Material" %in% names(artifact_data)) {
  print("\nArtifact Count by Material:")
  artifact_data %>%
    group_by(Material) %>%
    summarise(Count = n()) %>%
    print()
}

# --- Data Visualization ---
# Create a histogram of 'Depth (cm)'
if ("Depth..cm." %in% names(artifact_data)) {
  p1 <- ggplot(artifact_data, aes(x = Depth..cm.)) +
    geom_histogram(binwidth = 10, fill = "skyblue", color = "black") +
    labs(title = "Distribution of Artifact Depths", x = "Depth (cm)", y = "Frequency") +
    theme_minimal()
  print(p1)
  # ggsave("depth_histogram.png", plot = p1) # Uncomment to save the plot
}

# Create a scatter plot of 'Date (BP)' vs 'Depth (cm)'
if ("Date..BP." %in% names(artifact_data) && "Depth..cm." %in% names(artifact_data)) {
  p2 <- ggplot(artifact_data, aes(x = Date..BP., y = Depth..cm., color = Material)) +
    geom_point(alpha = 0.7) +
    labs(title = "Artifact Date vs. Depth", x = "Date (BP)", y = "Depth (cm)") +
    theme_minimal()
  print(p2)
  # ggsave("date_depth_scatter.png", plot = p2) # Uncomment to save the plot
}

print("\nAnalysis complete. Remember to replace 'artifact_data.csv' with your actual data file.")
