# Clear workspace (optional but recommended)
rm(list = ls())

# ---------- Load package ----------
# Install once if not already installed
if (!require(ggplot2)) install.packages("ggplot2", dependencies = TRUE)
library(ggplot2)

# ---------- Read CSV ----------
# Use forward slashes OR double backslashes
file_path <- "C:/Users/acer/Desktop/Bio-inspired/ga_results.csv"

ga_data <- read.csv(file_path, stringsAsFactors = FALSE)

# ---------- Inspect data ----------
print(names(ga_data))
print(head(ga_data))
str(ga_data)

# ---------- Rename columns (ONLY if needed) ----------
# Make sure file actually has 3 columns before renaming
if (ncol(ga_data) == 3) {
  names(ga_data) <- c("Generation", "Best", "Average")
}

# ---------- Convert to numeric if imported as text ----------
ga_data$Generation <- as.numeric(ga_data$Generation)
ga_data$Best       <- as.numeric(ga_data$Best)
ga_data$Average    <- as.numeric(ga_data$Average)

# ---------- Plot ----------
ggplot(ga_data, aes(x = Generation)) +
  geom_line(aes(y = Best, colour = "Best")) +
  geom_line(aes(y = Average, colour = "Average")) +
  labs(title = "GA Progress", x = "Generation", y = "Fitness") +
  scale_colour_manual(values = c("Best" = "blue", "Average" = "red")) +
  theme_minimal()
