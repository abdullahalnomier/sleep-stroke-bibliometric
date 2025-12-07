# Load necessary libraries
library(ggplot2)
library(dplyr)
library(readxl)
library(openxlsx)

# Set your file path
path <- "D:/Stroke/publicationyear.xlsx"

# Load your data from the specified file path
data <- read_excel(path)

# Remove the year 2025 if present (future year)
data <- data[data$`Publication Year` != 2025, ]

# Ensure that 2024 is included
data$`Publication Year` <- ifelse(data$`Publication Year` == 2024, 2024, data$`Publication Year`)

# Create a sequential number for years starting from 1
data$Year_Sequence <- seq(1, nrow(data))

# Sort countries by publication strength (descending)
country_order <- data %>%
  group_by(Country) %>%
  summarise(Total_Publications = sum(Publications, na.rm = TRUE)) %>%
  arrange(desc(Total_Publications)) %>%
  pull(Country)

# Filter data based on the sorted country order
data$Country <- factor(data$Country, levels = country_order)

# Remove "Future Country" from the data (if added previously)
data <- data[data$Country != "Future Country", ]

# Plot the bubble chart
ggplot(data, aes(x = `Publication Year`, y = Country, size = Publications, color = Country)) +
  geom_point(alpha = 0.6) +  # Add bubbles
  scale_size_continuous(range = c(3, 15)) +  # Adjust size range for bubbles
  labs(title = "Changing Trend of Annual Number of Publications (1999-2024)",
       x = "Year", y = "Country") +
  scale_x_continuous(
    breaks = seq(1999, 2024, by = 1),  # Show every year from 1999 to 2024
    labels = seq(1999, 2024, by = 1)
  ) +  # Set breaks to show each year
  theme_minimal() +  # Use a clean theme
  theme(
    text = element_text(family = "Calibri", size = 18),           # All text in Calibri, size 18
    axis.text.x = element_text(angle = 45, hjust = 1),          # X-axis text with angle
    axis.text.y = element_text(family = "Calibri", size = 18),     # Y-axis text
    axis.title.x = element_text(family = "Calibri", size = 18),    # X-axis title
    axis.title.y = element_text(family = "Calibri", size = 18),    # Y-axis title
    plot.title = element_text(family = "Calibri", size = 18, face = "bold", hjust = 0.5),  # Plot title
    plot.subtitle = element_text(hjust = 0.5)                  # Subtitle
  )

# Save the plot as high-quality image (300 DPI)
ggsave("publication_bubble_plot_sorted.png", dpi = 300, width = 10, height = 6, units = "in")

# Save the cleaned and reorganized data to an Excel file
output_file_path <- 'D:/Stroke/publication_analysis_sorted_1999_2024_updated.xlsx'
write.xlsx(data, output_file_path)

# Return the output file path for download
output_file_path
