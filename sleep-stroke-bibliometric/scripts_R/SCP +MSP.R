# Load required libraries
library(ggplot2)
library(dplyr)
library(tidyr)

# Your full data
data <- data.frame(
  Country = c("USA", "CHINA", "CANADA", "UNITED KINGDOM", "ITALY", 
              "GERMANY", "JAPAN", "AUSTRALIA", "FRANCE", "SWITZERLAND"),
  Articles = c(567, 160, 71, 58, 57, 47, 38, 36, 36, 27),
  Articles_percent = c(36.8, 10.4, 4.6, 3.8, 3.7, 3.1, 2.5, 2.3, 2.3, 1.8),
  SCP = c(510, 146, 58, 40, 41, 36, 36, 35, 23, 21),
  MCP = c(57, 14, 13, 18, 16, 11, 2, 1, 13, 6),
  MCP_percent = c(10.1, 8.8, 18.3, 31, 28.1, 23.4, 5.3, 2.8, 36.1, 22.2)
)

# Calculate SCP percentage (SCP as % of Articles)
data$SCP_percent <- (data$SCP / data$Articles) * 100

# View the calculated percentages
print("Data with SCP percentage:")
print(data[, c("Country", "SCP_percent", "MCP_percent")])

# Prepare data for plotting
data_plot <- data %>%
  pivot_longer(
    cols = c("SCP_percent", "MCP_percent"),
    names_to = "Metric",
    values_to = "Percentage"
  ) %>%
  mutate(
    Metric = factor(Metric, levels = c("SCP_percent", "MCP_percent")),
    Country = factor(Country, 
                     levels = rev(c("USA", "CHINA", "CANADA", "UNITED KINGDOM", "ITALY", 
                                    "GERMANY", "JAPAN", "AUSTRALIA", "FRANCE", "SWITZERLAND")))
  )

# Define colors (blue for SCP, orange for MCP - matching typical academic charts)
colors <- c("SCP_percent" = "#1f77b4",  # Blue
            "MCP_percent" = "#ff7f0e")  # Orange

# Create the plot
ggplot(data_plot, aes(x = Country, y = Percentage, fill = Metric)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.7), width = 0.6) +
  coord_flip() +
  scale_fill_manual(
    name = "",
    values = colors,
    labels = c("SCP (%)", "MCP (%)")
  ) +
  scale_y_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, 20),
    expand = expansion(mult = c(0, 0.05))
  ) +
  labs(
    title = "Single Country vs Multiple Country Publications",
    subtitle = "Percentage of Total Articles by Country",
    x = "",
    y = "Percentage (%)",
    caption = "SCP: Single Country Publications | MCP: Multiple Country Publications"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.minor.y = element_blank(),
    panel.grid.major.x = element_line(color = "grey90"),
    panel.grid.minor.x = element_blank(),
    axis.line.x = element_line(color = "black"),
    axis.ticks.x = element_line(color = "black"),
    legend.position = "top",
    legend.justification = "left",
    legend.box.spacing = unit(0, "cm"),
    plot.title = element_text(hjust = 0.5, face = "bold", size = 14),
    plot.subtitle = element_text(hjust = 0.5, size = 11, margin = margin(b = 10)),
    plot.caption = element_text(hjust = 0, size = 9, color = "gray50", margin = margin(t = 10)),
    axis.text.y = element_text(face = "bold", color = "black"),
    axis.title.x = element_text(margin = margin(t = 10))
  ) +
  guides(fill = guide_legend(reverse = FALSE))

# Alternative: Horizontal bars (like your original image example)
# This creates bars side by side for each country
ggplot(data, aes(x = Country)) +
  # SCP bar (blue)
  geom_segment(aes(y = 0, yend = SCP_percent, x = Country, xend = Country), 
               color = "#1f77b4", size = 6, alpha = 0.8, lineend = "round") +
  # MCP bar (orange) - slightly offset
  geom_segment(aes(y = 0, yend = MCP_percent, x = Country, xend = Country), 
               color = "#ff7f0e", size = 6, alpha = 0.8, lineend = "round",
               position = position_nudge(x = 0.25)) +
  coord_flip() +
  scale_y_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, 20),
    expand = expansion(mult = c(0, 0.05))
  ) +
  labs(
    title = "SCP vs MCP Comparison by Country",
    x = "",
    y = "Percentage (%)"
  ) +
  theme_minimal() +
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.major.x = element_line(color = "grey90"),
    axis.text.y = element_text(face = "bold", size = 11),
    plot.title = element_text(hjust = 0.5, face = "bold")
  ) +
  annotate("text", x = 10.7, y = 80, label = "SCP (%)", 
           color = "#1f77b4", fontface = "bold", size = 4) +
  annotate("text", x = 10.7, y = 60, label = "MCP (%)", 
           color = "#ff7f0e", fontface = "bold", size = 4)

# Optional: Create a summary table
summary_table <- data[, c("Country", "Articles", "SCP", "MCP", "SCP_percent", "MCP_percent")]
print("Summary Table:")
print(summary_table)









# Load required libraries
library(ggplot2)
library(dplyr)
library(tidyr)

# Your data
data <- data.frame(
  Country = c("USA", "CHINA", "CANADA", "UNITED KINGDOM", "ITALY", 
              "GERMANY", "JAPAN", "AUSTRALIA", "FRANCE", "SWITZERLAND"),
  Articles = c(567, 160, 71, 58, 57, 47, 38, 36, 36, 27),
  SCP = c(510, 146, 58, 40, 41, 36, 36, 35, 23, 21),
  MCP = c(57, 14, 13, 18, 16, 11, 2, 1, 13, 6),
  MCP_percent = c(10.1, 8.8, 18.3, 31, 28.1, 23.4, 5.3, 2.8, 36.1, 22.2)
)

# Calculate SCP percentage
data$SCP_percent <- (data$SCP / data$Articles) * 100

# Create long format for plotting
plot_data <- data %>%
  select(Country, SCP_percent, MCP_percent) %>%
  pivot_longer(
    cols = c(SCP_percent, MCP_percent),
    names_to = "Type",
    values_to = "Percentage"
  ) %>%
  mutate(
    Type = factor(Type, levels = c("SCP_percent", "MCP_percent")),
    Country = factor(Country, 
                     levels = rev(c("USA", "CHINA", "CANADA", "UNITED KINGDOM", "ITALY", 
                                    "GERMANY", "JAPAN", "AUSTRALIA", "FRANCE", "SWITZERLAND")))
  )

# Define the exact colors you want
colors <- c("SCP_percent" = "#1f77b4",  # Blue for SCP (from your image)
            "MCP_percent" = "#ff7f0e")  # Orange for MCP (from your image)

# Create the plot with side-by-side bars for each country
p <- ggplot(plot_data, aes(x = Country, y = Percentage, fill = Type)) +
  # Create bars
  geom_bar(stat = "identity", 
           position = position_dodge(width = 0.8),
           width = 0.7) +
  
  # Flip coordinates for horizontal bars
  coord_flip() +
  
  # Use our defined colors
  scale_fill_manual(
    name = "",
    values = colors,
    labels = c("SCP (%)", "MCP (%)")
  ) +
  
  # Set y-axis from 0 to 100 with breaks every 20
  scale_y_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, 20),
    expand = expansion(mult = c(0, 0.02))
  ) +
  
  # Add labels
  labs(
    x = "",
    y = "Percentage (%)",
    title = "SCP vs MCP Comparison by Country"
  ) +
  
  # Customize theme
  theme_minimal(base_size = 12) +
  theme(
    # Remove vertical grid lines
    panel.grid.major.y = element_blank(),
    panel.grid.minor.y = element_blank(),
    
    # Keep horizontal grid lines
    panel.grid.major.x = element_line(color = "grey90"),
    panel.grid.minor.x = element_blank(),
    
    # Style for axis
    axis.line.x = element_line(color = "black", size = 0.5),
    axis.ticks.x = element_line(color = "black", size = 0.5),
    
    # Legend at the top
    legend.position = "top",
    legend.justification = "left",
    legend.margin = margin(b = 5),
    legend.box.margin = margin(0, 0, 0, 0),
    
    # Title styling
    plot.title = element_text(hjust = 0.5, 
                              face = "bold", 
                              size = 14,
                              margin = margin(b = 10)),
    
    # Country labels
    axis.text.y = element_text(face = "bold", 
                               size = 11,
                               color = "black",
                               margin = margin(r = 10)),
    
    # Percentage labels
    axis.text.x = element_text(color = "black", size = 10),
    
    # Y-axis title
    axis.title.x = element_text(margin = margin(t = 10, b = 5),
                                size = 11),
    
    # Plot margins
    plot.margin = margin(20, 20, 20, 20)
  ) +
  
  # Ensure legend order
  guides(fill = guide_legend(reverse = FALSE))

# Display the plot
print(p)

# Save the plot
ggsave("SCP_MCP_comparison.png", p, width = 10, height = 7, dpi = 300, bg = "white")

# Create a table for reference
cat("\n--- Summary Table ---\n")
print(data %>% 
        select(Country, Articles, SCP_percent, MCP_percent) %>%
        arrange(desc(Articles)))

# Additional version: Create a data frame for better visualization
result_df <- data.frame(
  Country = rep(data$Country, 2),
  Type = rep(c("SCP", "MCP"), each = nrow(data)),
  Percentage = c(data$SCP_percent, data$MCP_percent)
)

cat("\n--- Percentage Values ---\n")
print(result_df)





# Stacked version (alternative)
p_stacked <- ggplot(plot_data, aes(x = Country, y = Percentage, fill = Type)) +
  geom_bar(stat = "identity", position = "stack", width = 0.7) +
  coord_flip() +
  scale_fill_manual(values = colors, labels = c("SCP (%)", "MCP (%)")) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 20)) +
  labs(x = "", y = "Percentage (%)", title = "SCP and MCP Distribution by Country") +
  theme_minimal() +
  theme(legend.position = "top")

print(p_stacked)














# Load required libraries
library(ggplot2)
library(dplyr)
library(tidyr)

# Your data
data <- data.frame(
  Country = c("USA", "CHINA", "CANADA", "UNITED KINGDOM", "ITALY", 
              "GERMANY", "JAPAN", "AUSTRALIA", "FRANCE", "SWITZERLAND"),
  SCP = c(510, 146, 58, 40, 41, 36, 36, 35, 23, 21),
  MCP_percent = c(10.1, 8.8, 18.3, 31, 28.1, 23.4, 5.3, 2.8, 36.1, 22.2)
)

# Calculate SCP percentage (assuming total = SCP + MCP, so SCP% = 100 - MCP%)
data$SCP_percent <- 100 - data$MCP_percent

# Display the calculated percentages
cat("SCP and MCP Percentages for All Countries:\n")
print(data[, c("Country", "SCP_percent", "MCP_percent")])
cat("\n")

# Prepare data for plotting - create a long format
plot_data <- data %>%
  pivot_longer(
    cols = c("SCP_percent", "MCP_percent"),
    names_to = "Type",
    values_to = "Percentage"
  ) %>%
  mutate(
    Type = factor(Type, levels = c("SCP_percent", "MCP_percent")),
    # Order countries based on total SCP count
    Country = factor(Country, levels = rev(c("USA", "CHINA", "CANADA", "UNITED KINGDOM", "ITALY", 
                                             "GERMANY", "JAPAN", "AUSTRALIA", "FRANCE", "SWITZERLAND")))
  )

# Define colors
colors <- c("SCP_percent" = "#1f77b4",  # Blue
            "MCP_percent" = "#ff7f0e")  # Orange

# Create the plot
p <- ggplot(plot_data, aes(x = Country, y = Percentage, fill = Type)) +
  geom_bar(stat = "identity", 
           position = position_dodge(width = 0.8),
           width = 0.7) +
  coord_flip() +
  
  # Use the defined colors
  scale_fill_manual(
    name = "",
    values = colors,
    labels = c("SCP (%)", "MCP (%)")
  ) +
  
  # Set y-axis from 0 to 100
  scale_y_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, 20),
    expand = expansion(mult = c(0, 0.02))
  ) +
  
  # Add labels
  labs(
    x = "",
    y = "Percentage (%)",
    title = "SCP and MCP Distribution by Country",
    caption = "SCP: Single Country Publications | MCP: Multiple Country Publications"
  ) +
  
  # Customize theme
  theme_minimal(base_size = 12) +
  theme(
    # Remove vertical grid lines
    panel.grid.major.y = element_blank(),
    panel.grid.minor.y = element_blank(),
    
    # Keep horizontal grid lines
    panel.grid.major.x = element_line(color = "grey90"),
    panel.grid.minor.x = element_blank(),
    
    # Style for axis
    axis.line.x = element_line(color = "black", size = 0.5),
    axis.ticks.x = element_line(color = "black", size = 0.5),
    
    # Legend at the top
    legend.position = "top",
    legend.justification = "left",
    legend.margin = margin(b = 5),
    
    # Title styling
    plot.title = element_text(hjust = 0.5, 
                              face = "bold", 
                              size = 14,
                              margin = margin(b = 10)),
    
    # Country labels
    axis.text.y = element_text(face = "bold", 
                               size = 11,
                               color = "black",
                               margin = margin(r = 10)),
    
    # Percentage labels
    axis.text.x = element_text(color = "black", size = 10),
    
    # Y-axis title
    axis.title.x = element_text(margin = margin(t = 10, b = 5)),
    
    # Caption
    plot.caption = element_text(hjust = 0, 
                                size = 9, 
                                color = "gray50", 
                                margin = margin(t = 10)),
    
    # Plot margins
    plot.margin = margin(20, 20, 20, 20)
  ) +
  
  # Ensure legend order
  guides(fill = guide_legend(reverse = FALSE))

# Display the plot
print(p)

# Save the plot
ggsave("SCP_MCP_distribution.png", p, width = 10, height = 7, dpi = 300, bg = "white")

# Create a summary table
cat("\n=============================================\n")
cat("SUMMARY TABLE: SCP AND MCP PERCENTAGES\n")
cat("=============================================\n\n")

summary_df <- data.frame(
  Country = data$Country,
  SCP_Count = data$SCP,
  SCP_Percent = round(data$SCP_percent, 1),
  MCP_Percent = data$MCP_percent,
  Total_Percent = round(data$SCP_percent + data$MCP_percent, 1)
)

print(summary_df)

# Alternative: Create a stacked bar chart
p_stacked <- ggplot(plot_data, aes(x = Country, y = Percentage, fill = Type)) +
  geom_bar(stat = "identity", width = 0.7) +
  coord_flip() +
  scale_fill_manual(values = colors, labels = c("SCP (%)", "MCP (%)")) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 20)) +
  labs(
    x = "",
    y = "Percentage (%)",
    title = "SCP and MCP Distribution (Stacked)",
    fill = ""
  ) +
  theme_minimal() +
  theme(
    legend.position = "top",
    panel.grid.major.y = element_blank(),
    axis.text.y = element_text(face = "bold")
  )

print(p_stacked)



















# Modify the factor levels for 'Country' to start from the top (original order)
plot_data <- data %>%
  pivot_longer(
    cols = c("SCP_percent", "MCP_percent"),
    names_to = "Type",
    values_to = "Percentage"
  ) %>%
  mutate(
    Type = factor(Type, levels = c("SCP_percent", "MCP_percent")),
    # Order countries based on the original sequence (from top to bottom)
    Country = factor(Country, levels = c("USA", "CHINA", "CANADA", "UNITED KINGDOM", "ITALY", 
                                         "GERMANY", "JAPAN", "AUSTRALIA", "FRANCE", "SWITZERLAND"))
  )






























# Load required libraries
library(ggplot2)
library(dplyr)
library(tidyr)

# Your data
data <- data.frame(
  Country = c("USA", "CHINA", "CANADA", "UNITED KINGDOM", "ITALY", 
              "GERMANY", "JAPAN", "AUSTRALIA", "FRANCE", "SWITZERLAND"),
  SCP = c(510, 146, 58, 40, 41, 36, 36, 35, 23, 21),
  MCP_percent = c(10.1, 8.8, 18.3, 31, 28.1, 23.4, 5.3, 2.8, 36.1, 22.2)
)

# Calculate SCP percentage (assuming total = SCP + MCP, so SCP% = 100 - MCP%)
data$SCP_percent <- 100 - data$MCP_percent

# Display the calculated percentages
cat("SCP and MCP Percentages for All Countries:\n")
print(data[, c("Country", "SCP_percent", "MCP_percent")])
cat("\n")

# Prepare data for plotting - create a long format
plot_data <- data %>%
  pivot_longer(
    cols = c("SCP_percent", "MCP_percent"),
    names_to = "Type",
    values_to = "Percentage"
  ) %>%
  mutate(
    Type = factor(Type, levels = c("SCP_percent", "MCP_percent")),
    # Order countries based on total SCP count
    Country = factor(Country, levels = rev(c("USA", "CHINA", "CANADA", "UNITED KINGDOM", "ITALY", 
                                             "GERMANY", "JAPAN", "AUSTRALIA", "FRANCE", "SWITZERLAND")))
  )

# Define colors
colors <- c("SCP_percent" = "#1f77b4",  # Blue
            "MCP_percent" = "#ff7f0e")  # Orange

# Create the plot
p <- ggplot(plot_data, aes(x = Country, y = Percentage, fill = Type)) +
  geom_bar(stat = "identity", 
           position = position_dodge(width = 0.8),
           width = 0.7) +
  coord_flip() +
  
  # Use the defined colors
  scale_fill_manual(
    name = "",
    values = colors,
    labels = c("SCP (%)", "MCP (%)")
  ) +
  
  # Set y-axis from 0 to 100
  scale_y_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, 20),
    expand = expansion(mult = c(0, 0.02))
  ) +
  
  # Add labels
  labs(
    x = "",
    y = "Percentage (%)",
    title = "SCP and MCP Distribution by Country",
    caption = "SCP: Single Country Publications | MCP: Multiple Country Publications"
  ) +
  
  # Customize theme
  theme_minimal(base_size = 12) +
  theme(
    # Remove vertical grid lines
    panel.grid.major.y = element_blank(),
    panel.grid.minor.y = element_blank(),
    
    # Keep horizontal grid lines
    panel.grid.major.x = element_line(color = "grey90"),
    panel.grid.minor.x = element_blank(),
    
    # Style for axis
    axis.line.x = element_line(color = "black", size = 0.5),
    axis.ticks.x = element_line(color = "black", size = 0.5),
    
    # Legend at the top
    legend.position = "top",
    legend.justification = "left",
    legend.margin = margin(b = 5),
    
    # Title styling
    plot.title = element_text(hjust = 0.5, 
                              face = "bold", 
                              size = 14,
                              margin = margin(b = 10)),
    
    # Country labels
    axis.text.y = element_text(face = "bold", 
                               size = 11,
                               color = "black",
                               margin = margin(r = 10)),
    
    # Percentage labels
    axis.text.x = element_text(color = "black", size = 10),
    
    # Y-axis title
    axis.title.x = element_text(margin = margin(t = 10, b = 5)),
    
    # Caption
    plot.caption = element_text(hjust = 0, 
                                size = 9, 
                                color = "gray50", 
                                margin = margin(t = 10)),
    
    # Plot margins
    plot.margin = margin(20, 20, 20, 20)
  ) +
  
  # Ensure legend order
  guides(fill = guide_legend(reverse = FALSE))

# Display the plot
print(p)

# Save the plot
ggsave("SCP_MCP_distribution.png", p, width = 10, height = 7, dpi = 300, bg = "white")

# Create a summary table
cat("\n=============================================\n")
cat("SUMMARY TABLE: SCP AND MCP PERCENTAGES\n")
cat("=============================================\n\n")

summary_df <- data.frame(
  Country = data$Country,
  SCP_Count = data$SCP,
  SCP_Percent = round(data$SCP_percent, 1),
  MCP_Percent = data$MCP_percent,
  Total_Percent = round(data$SCP_percent + data$MCP_percent, 1)
)

print(summary_df)

# Alternative: Create a stacked bar chart
p_stacked <- ggplot(plot_data, aes(x = Country, y = Percentage, fill = Type)) +
  geom_bar(stat = "identity", width = 0.7) +
  coord_flip() +
  scale_fill_manual(values = colors, labels = c("SCP (%)", "MCP (%)")) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 20)) +
  labs(
    x = "",
    y = "Percentage (%)",
    title = "SCP and MCP Distribution (Stacked)",
    fill = ""
  ) +
  theme_minimal() +
  theme(
    legend.position = "top",
    panel.grid.major.y = element_blank(),
    axis.text.y = element_text(face = "bold")
  )

print(p_stacked)







# Load required libraries
library(ggplot2)
library(dplyr)
library(tidyr)

# Your data
data <- data.frame(
  Country = c("USA", "CHINA", "CANADA", "UNITED KINGDOM", "ITALY", 
              "GERMANY", "JAPAN", "AUSTRALIA", "FRANCE", "SWITZERLAND"),
  SCP = c(510, 146, 58, 40, 41, 36, 36, 35, 23, 21),
  MCP_percent = c(10.1, 8.8, 18.3, 31, 28.1, 23.4, 5.3, 2.8, 36.1, 22.2)
)

# Calculate SCP percentage (assuming total = SCP + MCP, so SCP% = 100 - MCP%)
data$SCP_percent <- 100 - data$MCP_percent

# Display the calculated percentages
cat("SCP and MCP Percentages for All Countries:\n")
result_table <- data.frame(
  Country = data$Country,
  SCP_Percent = round(data$SCP_percent, 1),
  MCP_Percent = data$MCP_percent
)
print(result_table)
cat("\n")

# Prepare data for plotting
plot_data <- data %>%
  pivot_longer(
    cols = c("SCP_percent", "MCP_percent"),
    names_to = "Type",
    values_to = "Percentage"
  ) %>%
  mutate(
    Type = factor(Type, levels = c("SCP_percent", "MCP_percent")),
    # Order countries as in the original data
    Country = factor(Country, levels = rev(c("USA", "CHINA", "CANADA", "UNITED KINGDOM", "ITALY", 
                                             "GERMANY", "JAPAN", "AUSTRALIA", "FRANCE", "SWITZERLAND")))
  )

# Define colors - Blue for SCP%, Orange for MCP%
colors <- c("SCP_percent" = "#1f77b4",  # Blue
            "MCP_percent" = "#ff7f0e")  # Orange

# Create the plot with legend at top left
p <- ggplot(plot_data, aes(x = Country, y = Percentage, fill = Type)) +
  geom_bar(stat = "identity", 
           position = position_dodge(width = 0.8),
           width = 0.7) +
  coord_flip() +
  
  # Use the defined colors
  scale_fill_manual(
    name = "",
    values = colors,
    labels = c("SCP (%)", "MCP (%)")
  ) +
  
  # Set y-axis from 0 to 100
  scale_y_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, 20),
    expand = expansion(mult = c(0, 0.02))
  ) +
  
  # Add labels
  labs(
    x = "",
    y = "Percentage (%)",
    title = "SCP and MCP Distribution by Country"
  ) +
  
  # Customize theme with legend at top left
  theme_minimal(base_size = 12) +
  theme(
    # Remove vertical grid lines
    panel.grid.major.y = element_blank(),
    panel.grid.minor.y = element_blank(),
    
    # Keep horizontal grid lines
    panel.grid.major.x = element_line(color = "grey90"),
    panel.grid.minor.x = element_blank(),
    
    # Style for axis
    axis.line.x = element_line(color = "black", size = 0.5),
    axis.ticks.x = element_line(color = "black", size = 0.5),
    
    # Legend at top left
    legend.position = c(0, 1),  # Top left coordinates
    legend.justification = c(0, 1),  # Anchor point
    legend.box.just = "left",
    legend.margin = margin(5, 5, 5, 5),
    legend.background = element_rect(fill = "white", color = "grey80"),
    legend.key = element_rect(fill = "white", color = NA),
    legend.key.size = unit(0.4, "cm"),
    legend.text = element_text(size = 10),
    
    # Title styling
    plot.title = element_text(hjust = 0.5, 
                              face = "bold", 
                              size = 14,
                              margin = margin(b = 15)),
    
    # Country labels
    axis.text.y = element_text(face = "bold", 
                               size = 11,
                               color = "black",
                               margin = margin(r = 10)),
    
    # Percentage labels
    axis.text.x = element_text(color = "black", size = 10),
    
    # Y-axis title
    axis.title.x = element_text(margin = margin(t = 10, b = 5)),
    
    # Plot margins
    plot.margin = margin(40, 20, 20, 20)  # Extra space at top for legend
  ) +
  
  # Ensure legend order
  guides(fill = guide_legend(reverse = FALSE))

# Display the plot
print(p)

# Save the plot
ggsave("SCP_MCP_distribution.png", p, width = 10, height = 7, dpi = 300, bg = "white")

# Alternative: Create the plot with legend inside the plot area
p_inside <- ggplot(plot_data, aes(x = Country, y = Percentage, fill = Type)) +
  geom_bar(stat = "identity", 
           position = position_dodge(width = 0.8),
           width = 0.7) +
  coord_flip() +
  
  # Use the defined colors
  scale_fill_manual(
    name = "",
    values = colors,
    labels = c("SCP (%)", "MCP (%)")
  ) +
  
  # Set y-axis from 0 to 100
  scale_y_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, 20),
    expand = expansion(mult = c(0, 0.02))
  ) +
  
  # Add labels
  labs(
    x = "",
    y = "Percentage (%)",
    title = "SCP and MCP Distribution by Country"
  ) +
  
  # Add manual legend inside the plot
  annotate("rect", x = 9.5, y = 85, xmin = 9, xmax = 10, ymin = 85, ymax = 100, 
           fill = "#1f77b4", alpha = 0.8) +
  annotate("rect", x = 8.5, y = 85, xmin = 8, xmax = 9, ymin = 85, ymax = 100, 
           fill = "#ff7f0e", alpha = 0.8) +
  annotate("text", x = 9.5, y = 95, label = "SCP (%)", hjust = 0, size = 3.5, 
           fontface = "bold", color = "black") +
  annotate("text", x = 8.5, y = 95, label = "MCP (%)", hjust = 0, size = 3.5, 
           fontface = "bold", color = "black") +
  
  # Customize theme without legend
  theme_minimal(base_size = 12) +
  theme(
    # Remove vertical grid lines
    panel.grid.major.y = element_blank(),
    panel.grid.minor.y = element_blank(),
    
    # Keep horizontal grid lines
    panel.grid.major.x = element_line(color = "grey90"),
    panel.grid.minor.x = element_blank(),
    
    # Style for axis
    axis.line.x = element_line(color = "black", size = 0.5),
    axis.ticks.x = element_line(color = "black", size = 0.5),
    
    # Remove default legend
    legend.position = "none",
    
    # Title styling
    plot.title = element_text(hjust = 0.5, 
                              face = "bold", 
                              size = 14,
                              margin = margin(b = 10)),
    
    # Country labels
    axis.text.y = element_text(face = "bold", 
                               size = 11,
                               color = "black",
                               margin = margin(r = 10)),
    
    # Percentage labels
    axis.text.x = element_text(color = "black", size = 10),
    
    # Y-axis title
    axis.title.x = element_text(margin = margin(t = 10, b = 5)),
    
    # Plot margins
    plot.margin = margin(20, 20, 20, 20)
  )

# Display the alternative plot
print(p_inside)

# Create a summary table
cat("\n=============================================\n")
cat("FINAL RESULTS: SCP AND MCP PERCENTAGES\n")
cat("=============================================\n\n")

final_df <- data.frame(
  Country = data$Country,
  SCP_Count = data$SCP,
  SCP_Percent = round(data$SCP_percent, 1),
  MCP_Percent = data$MCP_percent
)

print(final_df)

# Export the data to CSV
write.csv(final_df, "SCP_MCP_results.csv", row.names = FALSE)
cat("\nData exported to 'SCP_MCP_results.csv'\n")









# Load required libraries
library(ggplot2)
library(dplyr)
library(tidyr)

# Your data
data <- data.frame(
  Country = c("USA", "CHINA", "CANADA", "UNITED KINGDOM", "ITALY", 
              "GERMANY", "JAPAN", "AUSTRALIA", "FRANCE", "SWITZERLAND"),
  SCP = c(510, 146, 58, 40, 41, 36, 36, 35, 23, 21),
  MCP_percent = c(10.1, 8.8, 18.3, 31, 28.1, 23.4, 5.3, 2.8, 36.1, 22.2)
)

# Calculate SCP percentage (assuming total = SCP + MCP, so SCP% = 100 - MCP%)
data$SCP_percent <- 100 - data$MCP_percent

# Display the calculated percentages
cat("SCP and MCP Percentages for All Countries:\n")
print(data[, c("Country", "SCP_percent", "MCP_percent")])
cat("\n")

# Prepare data for plotting - create a long format
plot_data <- data %>%
  pivot_longer(
    cols = c("SCP_percent", "MCP_percent"),
    names_to = "Type",
    values_to = "Percentage"
  ) %>%
  mutate(
    Type = factor(Type, levels = c("SCP_percent", "MCP_percent")),
    # Order countries based on total SCP count
    Country = factor(Country, levels = rev(c("USA", "CHINA", "CANADA", "UNITED KINGDOM", "ITALY", 
                                             "GERMANY", "JAPAN", "AUSTRALIA", "FRANCE", "SWITZERLAND")))
  )

# Define colors
colors <- c("SCP_percent" = "#1f77b4",  # Blue
            "MCP_percent" = "#ff7f0e")  # Orange

# Create the plot with enhancements
p <- ggplot(plot_data, aes(x = Country, y = Percentage, fill = Type)) +
  geom_bar(stat = "identity", 
           position = position_dodge(width = 0.8),
           width = 0.7) +
  coord_flip() +
  
  # Use the defined colors
  scale_fill_manual(
    name = "",
    values = colors,
    labels = c("SCP (%)", "MCP (%)")
  ) +
  
  # Set y-axis from 0 to 100
  scale_y_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, 20),
    expand = expansion(mult = c(0, 0.02))
  ) +
  
  # Add labels
  labs(
    x = "",
    y = "Percentage (%)",
    title = "SCP and MCP Distribution by Country",
    caption = "SCP: Single Country Publications | MCP: Multiple Country Publications"
  ) +
  
  # Customize theme to fit journal style
  theme_minimal(base_size = 12) +
  theme(
    # Use Arial font (ensure this is available in your system)
    text = element_text(family = "Arial"),
    
    # Remove vertical grid lines
    panel.grid.major.y = element_blank(),
    panel.grid.minor.y = element_blank(),
    
    # Keep horizontal grid lines
    panel.grid.major.x = element_line(color = "grey90"),
    panel.grid.minor.x = element_blank(),
    
    # Style for axis
    axis.line.x = element_line(color = "black", size = 0.5),
    axis.ticks.x = element_line(color = "black", size = 0.5),
    
    # Legend at the top
    legend.position = "top",
    legend.justification = "left",
    legend.margin = margin(b = 5),
    
    # Title styling
    plot.title = element_text(hjust = 0.5, 
                              face = "bold", 
                              size = 14,
                              margin = margin(b = 10)),
    
    # Country labels
    axis.text.y = element_text(face = "bold", 
                               size = 11,
                               color = "black",
                               margin = margin(r = 10)),
    
    # Percentage labels
    axis.text.x = element_text(color = "black", size = 10),
    
    # Y-axis title
    axis.title.x = element_text(margin = margin(t = 10, b = 5)),
    
    # Caption
    plot.caption = element_text(hjust = 0, 
                                size = 9, 
                                color = "gray50", 
                                margin = margin(t = 10)),
    
    # Plot margins
    plot.margin = margin(20, 20, 20, 20)
  ) +
  
  # Ensure legend order
  guides(fill = guide_legend(reverse = FALSE))

# Display the plot
print(p)

# Save the plot with journal's recommended resolution
ggsave("SCP_MCP_distribution_figure.jpg", p, width = 10, height = 7, dpi = 300, bg = "white")

# Create a summary table for the data
cat("\n=============================================\n")
cat("SUMMARY TABLE: SCP AND MCP PERCENTAGES\n")
cat("=============================================\n\n")

summary_df <- data.frame(
  Country = data$Country,
  SCP_Count = data$SCP,
  SCP_Percent = round(data$SCP_percent, 1),
  MCP_Percent = data$MCP_percent,
  Total_Percent = round(data$SCP_percent + data$MCP_percent, 1)
)

print(summary_df)

# Alternative: Create a stacked bar chart
p_stacked <- ggplot(plot_data, aes(x = Country, y = Percentage, fill = Type)) +
  geom_bar(stat = "identity", width = 0.7) +
  coord_flip() +
  scale_fill_manual(values = colors, labels = c("SCP (%)", "MCP (%)")) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 20)) +
  labs(
    x = "",
    y = "Percentage (%)",
    title = "SCP and MCP Distribution (Stacked)",
    fill = ""
  ) +
  theme_minimal() +
  theme(
    legend.position = "top",
    panel.grid.major.y = element_blank(),
    axis.text.y = element_text(face = "bold")
  )

print(p_stacked)










# Load required libraries
library(ggplot2)
library(dplyr)
library(tidyr)

# Your data
data <- data.frame(
  Country = c("USA", "CHINA", "CANADA", "UNITED KINGDOM", "ITALY", 
              "GERMANY", "JAPAN", "AUSTRALIA", "FRANCE", "SWITZERLAND"),
  SCP = c(510, 146, 58, 40, 41, 36, 36, 35, 23, 21),
  MCP_percent = c(10.1, 8.8, 18.3, 31, 28.1, 23.4, 5.3, 2.8, 36.1, 22.2)
)

# Calculate SCP percentage
data$SCP_percent <- 100 - data$MCP_percent

# Prepare data for plotting
plot_data <- data %>%
  pivot_longer(
    cols = c("SCP_percent", "MCP_percent"),
    names_to = "Type",
    values_to = "Percentage"
  ) %>%
  mutate(
    # Ensure SCP comes first (left side), then MCP (right side)
    Type = factor(Type, levels = c("SCP_percent", "MCP_percent")),
    # Order countries as specified
    Country = factor(Country, levels = rev(c("USA", "CHINA", "CANADA", "UNITED KINGDOM", "ITALY", 
                                             "GERMANY", "JAPAN", "AUSTRALIA", "FRANCE", "SWITZERLAND")))
  )

# Define colors - Blue for SCP%, Orange for MCP%
colors <- c("SCP_percent" = "#1f77b4",  # Blue (will be on LEFT side)
            "MCP_percent" = "#ff7f0e")  # Orange (will be on RIGHT side)

# Create the plot with TWO SEPARATE BARS per country
p <- ggplot(plot_data, aes(x = Country, y = Percentage, fill = Type)) +
  # Two bars per country, side by side
  geom_bar(stat = "identity", 
           position = position_dodge(width = 0.9),  # This creates side-by-side bars
           width = 0.85) +
  coord_flip() +  # Makes bars horizontal
  
  # Use the defined colors - SCP% (blue) will be on left, MCP% (orange) on right
  scale_fill_manual(
    name = "",
    values = colors,
    labels = c("SCP (%)", "MCP (%)")
  ) +
  
  # Set y-axis from 0 to 100
  scale_y_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, 20),
    expand = expansion(mult = c(0, 0.02))
  ) +
  
  # Add labels
  labs(
    x = "",
    y = "Percentage (%)",
    title = "Comparison of SCP% and MCP% by Country"
  ) +
  
  # Customize theme
  theme_minimal(base_size = 12) +
  theme(
    # Remove vertical grid lines
    panel.grid.major.y = element_blank(),
    panel.grid.minor.y = element_blank(),
    
    # Keep horizontal grid lines
    panel.grid.major.x = element_line(color = "grey90", size = 0.3),
    panel.grid.minor.x = element_blank(),
    
    # Style for axis
    axis.line.x = element_line(color = "black", size = 0.5),
    axis.ticks.x = element_line(color = "black", size = 0.5),
    axis.ticks.y = element_blank(),
    
    # Legend at the top left
    legend.position = "top",
    legend.justification = "left",
    legend.box = "horizontal",
    legend.box.just = "left",
    legend.margin = margin(0, 0, 5, 0),
    legend.box.margin = margin(0, 0, 0, 0),
    legend.key.size = unit(0.4, "cm"),
    legend.text = element_text(size = 10),
    
    # Title styling
    plot.title = element_text(hjust = 0.5, 
                              face = "bold", 
                              size = 14,
                              margin = margin(b = 10)),
    
    # Country labels
    axis.text.y = element_text(face = "bold", 
                               size = 11,
                               color = "black",
                               margin = margin(r = 10)),
    
    # Percentage labels
    axis.text.x = element_text(color = "black", size = 10),
    
    # Y-axis title
    axis.title.x = element_text(margin = margin(t = 10, b = 5)),
    
    # Plot margins
    plot.margin = margin(20, 20, 20, 20)
  ) +
  
  # Ensure the order in legend matches the order in plot
  guides(fill = guide_legend(
    override.aes = list(color = c("#1f77b4", "#ff7f0e")),
    keywidth = unit(1, "cm")
  ))

# Display the plot
print(p)

# Save the plot
ggsave("SCP_MCP_two_bars.png", p, width = 10, height = 7, dpi = 300, bg = "white")

# ============================================
# VERSION 2: With thicker bars and clearer separation
# ============================================

p2 <- ggplot(plot_data, aes(x = Country, y = Percentage, fill = Type)) +
  # Create bars with outline for clearer separation
  geom_bar(stat = "identity", 
           position = position_dodge(width = 0.9),
           width = 0.75,
           color = "white",  # White border between bars
           size = 0.5) +
  coord_flip() +
  
  # Colors
  scale_fill_manual(values = colors, labels = c("SCP (%)", "MCP (%)")) +
  
  # Y-axis
  scale_y_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, 20),
    expand = expansion(mult = c(0, 0.02))
  ) +
  
  # Labels
  labs(
    x = "",
    y = "Percentage (%)",
    title = "SCP% vs MCP% by Country",
    subtitle = "Two bars per country: Blue = SCP% (left), Orange = MCP% (right)"
  ) +
  
  # Minimal theme
  theme_minimal() +
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.major.x = element_line(color = "grey90"),
    legend.position = "top",
    legend.justification = "left",
    plot.title = element_text(hjust = 0.5, face = "bold", size = 14),
    plot.subtitle = element_text(hjust = 0.5, size = 10, color = "gray40"),
    axis.text.y = element_text(face = "bold", size = 11)
  )

print(p2)

# ============================================
# Create a summary table
# ============================================

cat("\n" + strrep("=", 60) + "\n")
cat("DATA SUMMARY: SCP% AND MCP% BY COUNTRY\n")
cat(strrep("=", 60) + "\n\n")

summary_df <- data %>%
  mutate(
    SCP_Percent = round(100 - MCP_percent, 1),
    MCP_Percent = round(MCP_percent, 1),
    Check_Total = SCP_Percent + MCP_Percent
  ) %>%
  select(Country, SCP_Count = SCP, SCP_Percent, MCP_Percent, Check_Total)

print(summary_df)

# Highlight the pattern
cat("\n" + strrep("-", 60) + "\n")
cat("KEY FINDINGS:\n")
cat(strrep("-", 60) + "\n")
cat("1. Highest SCP% (domestic focus):\n")
cat("   - Australia: ", round(100 - data$MCP_percent[data$Country == "AUSTRALIA"], 1), "%\n")
cat("   - Japan: ", round(100 - data$MCP_percent[data$Country == "JAPAN"], 1), "%\n")
cat("   - China: ", round(100 - data$MCP_percent[data$Country == "CHINA"], 1), "%\n\n")

cat("2. Highest MCP% (international collaboration):\n")
cat("   - France: ", data$MCP_percent[data$Country == "FRANCE"], "%\n")
cat("   - United Kingdom: ", data$MCP_percent[data$Country == "UNITED KINGDOM"], "%\n")
cat("   - Italy: ", data$MCP_percent[data$Country == "ITALY"], "%\n\n")

# Export data
write.csv(summary_df, "SCP_MCP_summary.csv", row.names = FALSE)
cat("Data exported to 'SCP_MCP_summary.csv'\n")

















# Load required libraries
library(ggplot2)
library(dplyr)
library(tidyr)

# Your data
data <- data.frame(
  Country = c("USA", "CHINA", "CANADA", "UNITED KINGDOM", "ITALY", 
              "GERMANY", "JAPAN", "AUSTRALIA", "FRANCE", "SWITZERLAND"),
  SCP = c(510, 146, 58, 40, 41, 36, 36, 35, 23, 21),
  MCP_percent = c(10.1, 8.8, 18.3, 31, 28.1, 23.4, 5.3, 2.8, 36.1, 22.2)
)

# Calculate SCP percentage (assuming total = SCP + MCP, so SCP% = 100 - MCP%)
data$SCP_percent <- 100 - data$MCP_percent

# Display the calculated percentages
cat("SCP and MCP Percentages for All Countries:\n")
print(data[, c("Country", "SCP_percent", "MCP_percent")])
cat("\n")

# Prepare data for plotting - create a long format
plot_data <- data %>%
  pivot_longer(
    cols = c("SCP_percent", "MCP_percent"),
    names_to = "Type",
    values_to = "Percentage"
  ) %>%
  mutate(
    Type = factor(Type, levels = c("SCP_percent", "MCP_percent")),
    # Order countries based on total SCP count
    Country = factor(Country, levels = rev(c("USA", "CHINA", "CANADA", "UNITED KINGDOM", "ITALY", 
                                             "GERMANY", "JAPAN", "AUSTRALIA", "FRANCE", "SWITZERLAND")))
  )

# Define colors
colors <- c("SCP_percent" = "#1f77b4",  # Blue
            "MCP_percent" = "#ff7f0e")  # Orange

# Create the plot with enhancements
p <- ggplot(plot_data, aes(x = Country, y = Percentage, fill = Type)) +
  geom_bar(stat = "identity", 
           position = position_dodge(width = 0.8),
           width = 0.7) +
  coord_flip() +
  
  # Use the defined colors
  scale_fill_manual(
    name = "",
    values = colors,
    labels = c("SCP (%)", "MCP (%)")
  ) +
  
  # Set y-axis from 0 to 100
  scale_y_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, 20),
    expand = expansion(mult = c(0, 0.02))
  ) +
  
  # Add labels
  labs(
    x = "",
    y = "Percentage (%)",
    title = "SCP AND SMP DISTRIBUTION BY COUNTRY",  # Updated title
    caption = "SCP: Single Country Publications | MCP: Multiple Country Publications"
  ) +
  
  # Customize theme to fit journal style
  theme_minimal(base_size = 20) +  # Increase font size to 20
  theme(
    # Use Arial font (ensure this is available in your system)
    text = element_text(family = "Arial"),
    
    # Remove vertical grid lines
    panel.grid.major.y = element_blank(),
    panel.grid.minor.y = element_blank(),
    
    # Keep horizontal grid lines
    panel.grid.major.x = element_line(color = "grey90"),
    panel.grid.minor.x = element_blank(),
    
    # Style for axis
    axis.line.x = element_line(color = "black", size = 0.5),
    axis.ticks.x = element_line(color = "black", size = 0.5),
    
    # Legend at the top
    legend.position = "top",
    legend.justification = "left",
    legend.margin = margin(b = 5),
    
    # Title styling
    plot.title = element_text(hjust = 0.5, 
                              face = "bold", 
                              size = 20,  # Increase title size
                              margin = margin(b = 10)),
    
    # Country labels
    axis.text.y = element_text(face = "bold", 
                               size = 16,  # Increase size of country labels
                               color = "black",
                               margin = margin(r = 10)),
    
    # Percentage labels
    axis.text.x = element_text(color = "black", size = 16),
    
    # Y-axis title
    axis.title.x = element_text(margin = margin(t = 10, b = 5)),
    
    # Caption
    plot.caption = element_text(hjust = 0, 
                                size = 14,  # Increase caption size
                                color = "gray50", 
                                margin = margin(t = 10)),
    
    # Plot margins
    plot.margin = margin(20, 20, 20, 20),
    
    # Border customization for the plot
    panel.border = element_rect(color = "black", size = 1)
  ) +
  
  # Ensure legend order
  guides(fill = guide_legend(reverse = FALSE))

# Display the plot
print(p)

# Save the plot with journal's recommended resolution
ggsave("SCP_MCP_distribution_figure.jpg", p, width = 10, height = 7, dpi = 300, bg = "white")

# Create a summary table for the data
cat("\n=============================================\n")
cat("SUMMARY TABLE: SCP AND MCP PERCENTAGES\n")
cat("=============================================\n\n")

summary_df <- data.frame(
  Country = data$Country,
  SCP_Count = data$SCP,
  SCP_Percent = round(data$SCP_percent, 1),
  MCP_Percent = data$MCP_percent,
  Total_Percent = round(data$SCP_percent + data$MCP_percent, 1)
)

print(summary_df)

# Alternative: Create a stacked bar chart
p_stacked <- ggplot(plot_data, aes(x = Country, y = Percentage, fill = Type)) +
  geom_bar(stat = "identity", width = 0.7) +
  coord_flip() +
  scale_fill_manual(values = colors, labels = c("SCP (%)", "MCP (%)")) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 20)) +
  labs(
    x = "",
    y = "Percentage (%)",
    title = "SCP and MCP Distribution (Stacked)",
    fill = ""
  ) +
  theme_minimal() +
  theme(
    legend.position = "top",
    panel.grid.major.y = element_blank(),
    axis.text.y = element_text(face = "bold")
  )

print(p_stacked)













# Load required libraries
library(ggplot2)
library(dplyr)
library(tidyr)

# Your data
data <- data.frame(
  Country = c("USA", "CHINA", "CANADA", "UNITED KINGDOM", "ITALY", 
              "GERMANY", "JAPAN", "AUSTRALIA", "FRANCE", "SWITZERLAND"),
  SCP = c(510, 146, 58, 40, 41, 36, 36, 35, 23, 21),
  MCP_percent = c(10.1, 8.8, 18.3, 31, 28.1, 23.4, 5.3, 2.8, 36.1, 22.2)
)

# Calculate SCP percentage (100 - MCP%)
data$SCP_percent <- 100 - data$MCP_percent

# Display calculated percentages
cat("SCP and MCP Percentages for All Countries:\n")
print(data.frame(
  Country = data$Country,
  SCP_Percent = round(data$SCP_percent, 1),
  MCP_Percent = data$MCP_percent
))
cat("\n")

# Prepare data for plotting
plot_data <- data %>%
  pivot_longer(
    cols = c("SCP_percent", "MCP_percent"),
    names_to = "Type",
    values_to = "Percentage"
  ) %>%
  mutate(
    Type = factor(Type, levels = c("SCP_percent", "MCP_percent")),
    # Order countries exactly as in your image (USA at top)
    Country = factor(Country, levels = rev(c("USA", "CHINA", "CANADA", 
                                             "UNITED KINGDOM", "ITALY", 
                                             "GERMANY", "JAPAN", 
                                             "AUSTRALIA", "FRANCE", 
                                             "SWITZERLAND")))
  )

# Define colors - exactly like your image
colors <- c("SCP_percent" = "#1f77b4",  # Blue for SCP
            "MCP_percent" = "#ff7f0e")  # Orange for MCP

# Create the plot - TWO BARS PER COUNTRY, SIDE BY SIDE
p <- ggplot(plot_data, aes(x = Country, y = Percentage, fill = Type)) +
  # Two bars per country, side by side
  geom_bar(stat = "identity", 
           position = position_dodge(width = 0.8),
           width = 0.7) +
  coord_flip() +  # Horizontal bars
  
  # Colors - blue for SCP (left), orange for MCP (right)
  scale_fill_manual(
    name = "",
    values = colors,
    labels = c("SCP (%)", "MCP (%)")
  ) +
  
  # Y-axis from 0 to 100%
  scale_y_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, 20),
    expand = expansion(mult = c(0, 0.02))
  ) +
  
  # Labels - minimal as in your image
  labs(
    x = "",
    y = "Percentage (%)"
  ) +
  
  # Theme - minimal like your image
  theme_minimal(base_size = 12) +
  theme(
    # Remove vertical grid lines
    panel.grid.major.y = element_blank(),
    panel.grid.minor.y = element_blank(),
    
    # Keep horizontal grid lines
    panel.grid.major.x = element_line(color = "grey90", size = 0.3),
    panel.grid.minor.x = element_blank(),
    
    # Axis styling
    axis.line.x = element_line(color = "black", size = 0.5),
    axis.ticks.x = element_line(color = "black", size = 0.5),
    axis.ticks.y = element_blank(),
    
    # Legend at top left (like your image has labels at the top)
    legend.position = "top",
    legend.justification = "left",
    legend.margin = margin(b = 5, t = 0),
    legend.box.margin = margin(0, 0, 0, 0),
    legend.text = element_text(size = 10),
    
    # Country labels
    axis.text.y = element_text(face = "bold", 
                               size = 11,
                               color = "black",
                               margin = margin(r = 10)),
    
    # Percentage labels
    axis.text.x = element_text(color = "black", size = 10),
    
    # Y-axis title
    axis.title.x = element_text(margin = margin(t = 10, b = 5)),
    
    # Remove plot title to match your image
    plot.title = element_blank(),
    
    # Plot margins
    plot.margin = margin(20, 20, 20, 20)
  )

# Display the plot
print(p)

# Save the plot
ggsave("SCP_MCP_figure.png", p, width = 10, height = 7, dpi = 300, bg = "white")

# ============================================
# ALTERNATIVE: Even simpler version (closest to your image)
# ============================================

p_simple <- ggplot(plot_data, aes(x = Country, y = Percentage, fill = Type)) +
  geom_bar(stat = "identity", 
           position = position_dodge(width = 0.8),
           width = 0.7,
           color = "white",  # White border between bars
           size = 0.3) +
  coord_flip() +
  scale_fill_manual(values = colors) +
  scale_y_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, 20),
    expand = expansion(mult = c(0, 0.02))
  ) +
  labs(x = NULL, y = "Percentage (%)") +
  theme_minimal() +
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.major.x = element_line(color = "grey90"),
    axis.text.y = element_text(face = "bold", size = 11),
    axis.text.x = element_text(size = 10),
    axis.title.x = element_text(margin = margin(t = 10)),
    legend.position = "none"  # No legend in the simple version
  ) +
  # Add text labels for SCP and MCP at the top (like your image)
  annotate("text", x = 10.7, y = 85, label = "SCP (%)", 
           color = "#1f77b4", fontface = "bold", size = 4, hjust = 0) +
  annotate("text", x = 10.7, y = 65, label = "MCP (%)", 
           color = "#ff7f0e", fontface = "bold", size = 4, hjust = 0)

print(p_simple)

# Save the simple version
ggsave("SCP_MCP_figure_simple.png", p_simple, width = 10, height = 7, dpi = 300, bg = "white")

# ============================================
# Create summary table
# ============================================

cat("\n" + strrep("=", 60) + "\n")
cat("FINAL DATA SUMMARY\n")
cat(strrep("=", 60) + "\n\n")

summary_df <- data.frame(
  Country = data$Country,
  SCP_Count = data$SCP,
  SCP_Percent = round(data$SCP_percent, 1),
  MCP_Percent = data$MCP_percent,
  Total_Percent = round(data$SCP_percent + data$MCP_percent, 1)
)

print(summary_df)

# Export to CSV
write.csv(summary_df, "SCP_MCP_data_summary.csv", row.names = FALSE)
cat("\nData exported to 'SCP_MCP_data_summary.csv'\n")

# ============================================
# Display key findings
# ============================================

cat("\n" + strrep("-", 60) + "\n")
cat("KEY INSIGHTS FROM THE DATA:\n")
cat(strrep("-", 60) + "\n")

# Sort by SCP% (domestic focus)
sorted_scp <- summary_df[order(-summary_df$SCP_Percent), ]

cat("\n1. Countries with HIGHEST domestic collaboration (SCP%):\n")
for(i in 1:3) {
  cat(sprintf("   %d. %s: %.1f%% SCP, %.1f%% MCP\n", 
              i, 
              sorted_scp$Country[i],
              sorted_scp$SCP_Percent[i],
              sorted_scp$MCP_Percent[i]))
}

# Sort by MCP% (international collaboration)
sorted_mcp <- summary_df[order(-summary_df$MCP_Percent), ]

cat("\n2. Countries with HIGHEST international collaboration (MCP%):\n")
for(i in 1:3) {
  cat(sprintf("   %d. %s: %.1f%% MCP, %.1f%% SCP\n", 
              i, 
              sorted_mcp$Country[i],
              sorted_mcp$MCP_Percent[i],
              sorted_mcp$SCP_Percent[i]))
}






Alternative: Create a stacked bar chart
p_stacked <- ggplot(plot_data, aes(x = Country, y = Percentage, fill = Type)) +
  geom_bar(stat = "identity", width = 0.7) +
  coord_flip() +
  scale_fill_manual(values = colors, labels = c("SCP (%)", "MCP (%)")) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 20)) +
  labs(
    x = "",
    y = "Percentage (%)",
    title = "SCP and MCP Distribution (Stacked)",
    fill = ""
  ) +
  theme_minimal() +
  theme(
    legend.position = "top",
    panel.grid.major.y = element_blank(),
    axis.text.y = element_text(face = "bold")
  )

print(p_stacked)








# Create the plot with enhancements
p <- ggplot(plot_data, aes(x = Country, y = Percentage, fill = Type)) +
  geom_bar(stat = "identity", 
           position = position_dodge(width = 0.8),
           width = 0.7) +
  coord_flip() +
  
  # Use the defined colors
  scale_fill_manual(
    name = "",
    values = colors,
    labels = c("SCP (%)", "MCP (%)")
  ) +
  
  # Set y-axis from 0 to 100
  scale_y_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, 20),
    expand = expansion(mult = c(0, 0.02))
  ) +
  
  # Add labels with updated title
  labs(
    x = "",
    y = "Percentage (%)",
    title = "SCP AND SMP DISTRIBUTION BY COUNTRY",  # Updated title
    caption = "SCP: Single Country Publications | MCP: Multiple Country Publications"
  ) +
  
  # Customize theme to fit journal style
  theme_minimal(base_size = 20) +  # Increase font size to 20
  theme(
    # Use Arial font (ensure this is available in your system)
    text = element_text(family = "Arial"),
    
    # Remove vertical grid lines
    panel.grid.major.y = element_blank(),
    panel.grid.minor.y = element_blank(),
    
    # Keep horizontal grid lines
    panel.grid.major.x = element_line(color = "grey90"),
    panel.grid.minor.x = element_blank(),
    
    # Style for axis
    axis.line.x = element_line(color = "black", size = 0.5),
    axis.ticks.x = element_line(color = "black", size = 0.5),
    
    # Legend at the top
    legend.position = "top",
    legend.justification = "left",
    legend.margin = margin(b = 5),
    
    # Title styling
    plot.title = element_text(hjust = 0.5, 
                              face = "bold", 
                              size = 20,  # Increase title size
                              margin = margin(b = 10)),
    
    # Country labels
    axis.text.y = element_text(face = "bold", 
                               size = 16,  # Increase size of country labels
                               color = "black",
                               margin = margin(r = 10)),
    
    # Percentage labels
    axis.text.x = element_text(color = "black", size = 16),
    
    # Y-axis title
    axis.title.x = element_text(margin = margin(t = 10, b = 5)),
    
    # Caption
    plot.caption = element_text(hjust = 0, 
                                size = 14,  # Increase caption size
                                color = "gray50", 
                                margin = margin(t = 10)),
    
    # Plot margins
    plot.margin = margin(20, 20, 20, 20),
    
    # Border customization for the plot
    panel.border = element_rect(color = "black", size = 1)
  ) +
  
  # Ensure legend order
  guides(fill = guide_legend(reverse = FALSE))

# Display the plot
print(p)






















# ============================================================================
# SCP AND MCP VISUALIZATION - IMPROVED VERSION
# ============================================================================

# ----------------------------------------------------------------------------
# 1. SETUP AND DEPENDENCIES
# ----------------------------------------------------------------------------

# Load required libraries with error handling
required_packages <- c("ggplot2", "dplyr", "tidyr")
missing_packages <- required_packages[!required_packages %in% installed.packages()[, "Package"]]

if (length(missing_packages) > 0) {
  cat("Installing missing packages:", paste(missing_packages, collapse = ", "), "\n")
  install.packages(missing_packages, dependencies = TRUE)
}

# Load libraries quietly
suppressPackageStartupMessages({
  library(ggplot2)
  library(dplyr)
  library(tidyr)
})

# ----------------------------------------------------------------------------
# 2. DATA PREPARATION
# ----------------------------------------------------------------------------

# Define data in a cleaner way
country_data <- tibble::tribble(
  ~Country, ~SCP, ~MCP_percent,
  "USA", 510, 10.1,
  "CHINA", 146, 8.8,
  "CANADA", 58, 18.3,
  "UNITED KINGDOM", 40, 31,
  "ITALY", 41, 28.1,
  "GERMANY", 36, 23.4,
  "JAPAN", 36, 5.3,
  "AUSTRALIA", 35, 2.8,
  "FRANCE", 23, 36.1,
  "SWITZERLAND", 21, 22.2
)

# Calculate SCP percentage
country_data <- country_data %>%
  mutate(
    SCP_percent = 100 - MCP_percent,
    # Ensure percentages are rounded appropriately
    SCP_percent = round(SCP_percent, 1),
    MCP_percent = round(MCP_percent, 1)
  )

# ----------------------------------------------------------------------------
# 3. DATA VALIDATION AND SUMMARY
# ----------------------------------------------------------------------------

# Validate that percentages sum to 100% for each country
validation_check <- country_data %>%
  mutate(
    Total_Percent = SCP_percent + MCP_percent,
    Check_Pass = Total_Percent == 100
  )

cat("=" * 60, "\n")
cat("DATA VALIDATION CHECK\n")
cat("=" * 60, "\n")
if (all(validation_check$Check_Pass)) {
  cat("✓ All percentages sum to 100% correctly\n\n")
} else {
  cat("✗ Some percentages do not sum to 100%:\n")
  print(validation_check %>% filter(!Check_Pass))
}

# Display the calculated percentages
cat("\nSCP AND MCP PERCENTAGES FOR ALL COUNTRIES:\n")
cat("-" * 50, "\n")

print_data <- country_data %>%
  select(Country, SCP, SCP_percent, MCP_percent) %>%
  arrange(desc(SCP))

print(print_data)

# ----------------------------------------------------------------------------
# 4. DATA TRANSFORMATION FOR PLOTTING
# ----------------------------------------------------------------------------

# Define country order (USA at top, Switzerland at bottom)
country_order <- rev(c("USA", "CHINA", "CANADA", "UNITED KINGDOM", "ITALY",
                       "GERMANY", "JAPAN", "AUSTRALIA", "FRANCE", "SWITZERLAND"))

# Transform to long format
plot_data <- country_data %>%
  select(Country, SCP_percent, MCP_percent) %>%
  pivot_longer(
    cols = -Country,
    names_to = "Metric",
    values_to = "Percentage"
  ) %>%
  mutate(
    Metric = factor(Metric,
                    levels = c("SCP_percent", "MCP_percent"),
                    labels = c("SCP (%)", "MCP (%)")),
    Country = factor(Country, levels = country_order)
  )

# ----------------------------------------------------------------------------
# 5. VISUALIZATION SETTINGS
# ----------------------------------------------------------------------------

# Color definitions (consistent with original design)
color_palette <- c(
  "SCP (%)" = "#1f77b4",  # Blue
  "MCP (%)" = "#ff7f0e"   # Orange
)

# Theme settings
plot_theme <- theme_minimal(base_size = 12) +
  theme(
    # Grid lines
    panel.grid.major.y = element_blank(),
    panel.grid.minor.y = element_blank(),
    panel.grid.major.x = element_line(color = "grey90", linewidth = 0.3),
    panel.grid.minor.x = element_blank(),
    
    # Axes
    axis.line.x = element_line(color = "black", linewidth = 0.5),
    axis.ticks.x = element_line(color = "black", linewidth = 0.5),
    axis.ticks.y = element_blank(),
    
    # Text elements
    axis.text.y = element_text(face = "bold", size = 11,
                               color = "black", margin = margin(r = 10)),
    axis.text.x = element_text(color = "black", size = 10),
    axis.title.x = element_text(margin = margin(t = 10, b = 5)),
    
    # Legend
    legend.position = "top",
    legend.justification = "left",
    legend.margin = margin(b = 5),
    legend.box.margin = margin(0, 0, 0, 0),
    
    # Title and caption
    plot.title = element_text(hjust = 0.5, face = "bold",
                              size = 14, margin = margin(b = 10)),
    plot.caption = element_text(hjust = 0, size = 9,
                                color = "gray50", margin = margin(t = 10)),
    
    # Plot margins
    plot.margin = margin(20, 20, 20, 20)
  )

# ----------------------------------------------------------------------------
# 6. CREATE MAIN VISUALIZATION
# ----------------------------------------------------------------------------

# Create the main plot (side-by-side bars)
main_plot <- ggplot(plot_data, aes(x = Country, y = Percentage, fill = Metric)) +
  # Geometries
  geom_bar(
    stat = "identity",
    position = position_dodge(width = 0.8),
    width = 0.7,
    color = "white",        # White border for clean separation
    linewidth = 0.2         # Thin border
  ) +
  
  # Coordinate system
  coord_flip() +
  
  # Scales
  scale_fill_manual(
    name = "",
    values = color_palette
  ) +
  scale_y_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, 20),
    expand = expansion(mult = c(0, 0.02))
  ) +
  
  # Labels
  labs(
    x = "",
    y = "Percentage (%)",
    title = "SCP and MCP Distribution by Country",
    caption = "SCP: Single Country Publications | MCP: Multiple Country Publications"
  ) +
  
  # Apply theme
  plot_theme

# Display the plot
print(main_plot)

# ----------------------------------------------------------------------------
# 7. EXPORT VISUALIZATION
# ----------------------------------------------------------------------------

# Define export settings
export_settings <- list(
  png = list(width = 10, height = 7, dpi = 300),
  pdf = list(width = 10, height = 7),
  svg = list(width = 10, height = 7)
)

# Save in multiple formats
save_plot <- function(plot, filename, format = "png") {
  if (format == "png") {
    ggsave(
      filename = paste0(filename, ".png"),
      plot = plot,
      width = export_settings$png$width,
      height = export_settings$png$height,
      dpi = export_settings$png$dpi,
      bg = "white"
    )
  } else if (format == "pdf") {
    ggsave(
      filename = paste0(filename, ".pdf"),
      plot = plot,
      width = export_settings$pdf$width,
      height = export_settings$pdf$height
    )
  } else if (format == "svg") {
    ggsave(
      filename = paste0(filename, ".svg"),
      plot = plot,
      width = export_settings$svg$width,
      height = export_settings$svg$height
    )
  }
}

# Save the main plot
cat("\nSaving visualizations...\n")
save_plot(main_plot, "SCP_MCP_Distribution", "png")
cat("✓ Saved: SCP_MCP_Distribution.png\n")

# ----------------------------------------------------------------------------
# 8. CREATE ALTERNATIVE STACKED VISUALIZATION (OPTIONAL)
# ----------------------------------------------------------------------------

# Optional: Create stacked version
stacked_plot <- ggplot(plot_data, aes(x = Country, y = Percentage, fill = Metric)) +
  geom_bar(stat = "identity", position = "stack", width = 0.7) +
  coord_flip() +
  scale_fill_manual(values = color_palette) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 20)) +
  labs(
    x = "",
    y = "Percentage (%)",
    title = "SCP and MCP Distribution (Stacked)",
    fill = ""
  ) +
  plot_theme +
  theme(
    legend.position = "top",
    panel.grid.major.y = element_blank()
  )

# Save stacked version
save_plot(stacked_plot, "SCP_MCP_Stacked", "png")
cat("✓ Saved: SCP_MCP_Stacked.png\n")

# ----------------------------------------------------------------------------
# 9. CREATE COMPREHENSIVE SUMMARY
# ----------------------------------------------------------------------------

# Create detailed summary
detailed_summary <- country_data %>%
  mutate(
    Total_Publications = round(SCP / (SCP_percent / 100)),  # Estimate total
    MCP_Count = round(Total_Publications * (MCP_percent / 100))
  ) %>%
  select(
    Country,
    SCP_Count = SCP,
    MCP_Count,
    SCP_Percent = SCP_percent,
    MCP_Percent = MCP_percent,
    Total_Percent = Total_Publications
  ) %>%
  arrange(desc(SCP_Count))

# Display summary
cat("\n", "=" * 60, "\n", sep = "")
cat("COMPREHENSIVE DATA SUMMARY\n")
cat("=" * 60, "\n\n")

print(detailed_summary)

# Export summary to CSV
write.csv(detailed_summary, "SCP_MCP_Detailed_Summary.csv", row.names = FALSE)
cat("\n✓ Data exported to: SCP_MCP_Detailed_Summary.csv\n")

# ----------------------------------------------------------------------------
# 10. KEY INSIGHTS
# ----------------------------------------------------------------------------

cat("\n", "=" * 60, "\n", sep = "")
cat("KEY INSIGHTS\n")
cat("=" * 60, "\n\n")

# Top countries by SCP% (domestic focus)
top_scp <- detailed_summary %>%
  arrange(desc(SCP_Percent)) %>%
  slice(1:3)

cat("1. HIGHEST DOMESTIC COLLABORATION (SCP%):\n")
for (i in 1:nrow(top_scp)) {
  cat(sprintf("   %d. %-15s: %5.1f%% SCP | %5.1f%% MCP\n",
              i,
              top_scp$Country[i],
              top_scp$SCP_Percent[i],
              top_scp$MCP_Percent[i]))
}

# Top countries by MCP% (international collaboration)
top_mcp <- detailed_summary %>%
  arrange(desc(MCP_Percent)) %>%
  slice(1:3)

cat("\n2. HIGHEST INTERNATIONAL COLLABORATION (MCP%):\n")
for (i in 1:nrow(top_mcp)) {
  cat(sprintf("   %d. %-15s: %5.1f%% MCP | %5.1f%% SCP\n",
              i,
              top_mcp$Country[i],
              top_mcp$MCP_Percent[i],
              top_mcp$SCP_Percent[i]))
}

# Statistics
cat("\n3. OVERALL STATISTICS:\n")
cat(sprintf("   • Average SCP%%: %.1f%%\n", mean(detailed_summary$SCP_Percent)))
cat(sprintf("   • Average MCP%%: %.1f%%\n", mean(detailed_summary$MCP_Percent)))
cat(sprintf("   • Range of SCP%%: %.1f%% to %.1f%%\n",
            min(detailed_summary$SCP_Percent),
            max(detailed_summary$SCP_Percent)))
cat(sprintf("   • Range of MCP%%: %.1f%% to %.1f%%\n",
            min(detailed_summary$MCP_Percent),
            max(detailed_summary$MCP_Percent)))

# ----------------------------------------------------------------------------
# 11. SESSION INFORMATION
# ----------------------------------------------------------------------------

cat("\n", "=" * 60, "\n", sep = "")
cat("SESSION INFORMATION\n")
cat("=" * 60, "\n")

session_info <- sessionInfo()
cat("\nR version:", session_info$R.version$version.string)
cat("\nPlatform:", session_info$platform)
cat("\nPackages loaded:\n")
for (pkg in required_packages) {
  cat(sprintf("  • %s v%s\n", pkg, packageVersion(pkg)))
}

cat("\n✓ Analysis completed successfully!\n")










# Load required libraries
library(ggplot2)
library(dplyr)
library(tidyr)

# Your data
data <- data.frame(
  Country = c("USA", "CHINA", "CANADA", "UNITED KINGDOM", "ITALY", 
              "GERMANY", "JAPAN", "AUSTRALIA", "FRANCE", "SWITZERLAND"),
  SCP = c(510, 146, 58, 40, 41, 36, 36, 35, 23, 21),
  MCP_percent = c(10.1, 8.8, 18.3, 31, 28.1, 23.4, 5.3, 2.8, 36.1, 22.2)
)

# Calculate SCP percentage (assuming total = SCP + MCP, so SCP% = 100 - MCP%)
data$SCP_percent <- 100 - data$MCP_percent

# Prepare data for plotting - create a long format
plot_data <- data %>%
  pivot_longer(
    cols = c("SCP_percent", "MCP_percent"),
    names_to = "Type",
    values_to = "Percentage"
  ) %>%
  mutate(
    Type = factor(Type, levels = c("SCP_percent", "MCP_percent")),
    # Order countries based on total SCP count
    Country = factor(Country, levels = rev(c("USA", "CHINA", "CANADA", "UNITED KINGDOM", "ITALY", 
                                             "GERMANY", "JAPAN", "AUSTRALIA", "FRANCE", "SWITZERLAND")))
  )

# Define colors
colors <- c("SCP_percent" = "#1f77b4",  # Blue
            "MCP_percent" = "#ff7f0e")  # Orange

# Create the plot with required adjustments
p <- ggplot(plot_data, aes(x = Country, y = Percentage, fill = Type)) +
  geom_bar(stat = "identity", 
           position = position_dodge(width = 0.8),
           width = 0.7) +
  coord_flip() +
  
  # Use the defined colors
  scale_fill_manual(
    name = "",
    values = colors,
    labels = c("SCP (%)", "MCP (%)")
  ) +
  
  # Set y-axis from 0 to 100
  scale_y_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, 20),
    expand = expansion(mult = c(0, 0.02))
  ) +
  
  # Add labels
  labs(
    x = "",
    y = "Percentage (%)",
    title = "SCP AND SMP DISTRIBUTION BY COUNTRY",  # Title updated
    caption = "Figure 1: SCP and MCP Distribution by Country. SCP represents Single Country Publications and MCP represents Multiple Country Publications."
  ) +
  
  # Customize theme to fit journal style
  theme_minimal(base_size = 20) +  # Set the base font size to 20
  theme(
    # Use Arial font (ensure this is available in your system)
    text = element_text(family = "Arial"),
    
    # Remove vertical grid lines
    panel.grid.major.y = element_blank(),
    panel.grid.minor.y = element_blank(),
    
    # Keep horizontal grid lines
    panel.grid.major.x = element_line(color = "grey90"),
    panel.grid.minor.x = element_blank(),
    
    # Style for axis
    axis.line.x = element_line(color = "black", size = 0.5),
    axis.ticks.x = element_line(color = "black", size = 0.5),
    
    # Legend at the top
    legend.position = "top",
    legend.justification = "left",
    legend.margin = margin(b = 5),
    
    # Title styling
    plot.title = element_text(hjust = 0.5, 
                              face = "bold", 
                              size = 20,  # Increased title size
                              margin = margin(b = 10)),
    
    # Country labels
    axis.text.y = element_text(face = "bold", 
                               size = 16,  # Increased country label size
                               color = "black",
                               margin = margin(r = 10)),
    
    # Percentage labels
    axis.text.x = element_text(color = "black", size = 16),
    
    # Y-axis title
    axis.title.x = element_text(margin = margin(t = 10, b = 5)),
    
    # Caption styling
    plot.caption = element_text(hjust = 0, 
                                size = 14,  # Increased caption size
                                color = "gray50", 
                                margin = margin(t = 10)),
    
    # Plot margins and border
    plot.margin = margin(20, 20, 20, 20),
    panel.border = element_rect(color = "black", size = 1)
  ) +
  
  # Ensure legend order
  guides(fill = guide_legend(reverse = FALSE))

# Display the plot
print(p)

# Save the plot as a high-resolution .jpg file in the required format
ggsave("D:/Article/Analysis/Figure_1_SCP_MCP_distribution_figure.jpg", p, width = 10, height = 7, dpi = 600, bg = "white")

# Create a summary table for the data
cat("\n=============================================\n")
cat("SUMMARY TABLE: SCP AND MCP PERCENTAGES\n")
cat("=============================================\n\n")

summary_df <- data.frame(
  Country = data$Country,
  SCP_Count = data$SCP,
  SCP_Percent = round(data$SCP_percent, 1),
  MCP_Percent = data$MCP_percent,
  Total_Percent = round(data$SCP_percent + data$MCP_percent, 1)
)

print(summary_df)








# Load required libraries
library(ggplot2)
library(dplyr)
library(tidyr)

# Your data
data <- data.frame(
  Country = c("USA", "CHINA", "CANADA", "UNITED KINGDOM", "ITALY", 
              "GERMANY", "JAPAN", "AUSTRALIA", "FRANCE", "SWITZERLAND"),
  SCP = c(510, 146, 58, 40, 41, 36, 36, 35, 23, 21),
  MCP_percent = c(10.1, 8.8, 18.3, 31, 28.1, 23.4, 5.3, 2.8, 36.1, 22.2)
)

# Calculate SCP percentage (assuming total = SCP + MCP, so SCP% = 100 - MCP%)
data$SCP_percent <- 100 - data$MCP_percent

# Prepare data for plotting - create a long format
plot_data <- data %>%
  pivot_longer(
    cols = c("SCP_percent", "MCP_percent"),
    names_to = "Type",
    values_to = "Percentage"
  ) %>%
  mutate(
    Type = factor(Type, levels = c("SCP_percent", "MCP_percent")),
    # Order countries based on total SCP count
    Country = factor(Country, levels = rev(c("USA", "CHINA", "CANADA", "UNITED KINGDOM", "ITALY", 
                                             "GERMANY", "JAPAN", "AUSTRALIA", "FRANCE", "SWITZERLAND")))
  )

# Define colors
colors <- c("SCP_percent" = "#1f77b4",  # Blue
            "MCP_percent" = "#ff7f0e")  # Orange

# Create the plot without the top title
p <- ggplot(plot_data, aes(x = Country, y = Percentage, fill = Type)) +
  geom_bar(stat = "identity", 
           position = position_dodge(width = 0.8),
           width = 0.7) +
  coord_flip() +
  
  # Use the defined colors
  scale_fill_manual(
    name = "",
    values = colors,
    labels = c("SCP (%)", "MCP (%)")
  ) +
  
  # Set y-axis from 0 to 100
  scale_y_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, 20),
    expand = expansion(mult = c(0, 0.02))
  ) +
  
  # Add labels (removed title as per request)
  labs(
    x = "",
    y = "Percentage (%)",
    caption = "SCP: Single Country Publications | MCP: Multiple Country Publications"
  ) +
  
  # Customize theme
  theme_minimal(base_size = 12) +
  theme(
    # Remove vertical grid lines
    panel.grid.major.y = element_blank(),
    panel.grid.minor.y = element_blank(),
    
    # Keep horizontal grid lines
    panel.grid.major.x = element_line(color = "grey90"),
    panel.grid.minor.x = element_blank(),
    
    # Style for axis
    axis.line.x = element_line(color = "black", size = 0.5),
    axis.ticks.x = element_line(color = "black", size = 0.5),
    
    # Legend at the top
    legend.position = "top",
    legend.justification = "left",
    legend.margin = margin(b = 5),
    
    # Title styling
    plot.title = element_text(hjust = 0.5, 
                              face = "bold", 
                              size = 14,
                              margin = margin(b = 10)),
    
    # Country labels
    axis.text.y = element_text(face = "bold", 
                               size = 11,
                               color = "black",
                               margin = margin(r = 10)),
    
    # Percentage labels
    axis.text.x = element_text(color = "black", size = 10),
    
    # Y-axis title
    axis.title.x = element_text(margin = margin(t = 10, b = 5)),
    
    # Caption
    plot.caption = element_text(hjust = 0, 
                                size = 9, 
                                color = "gray50", 
                                margin = margin(t = 10)),
    
    # Plot margins
    plot.margin = margin(20, 20, 20, 20)
  ) +
  
  # Ensure legend order
  guides(fill = guide_legend(reverse = FALSE))

# Display the plot
print(p)

# Save the plot
ggsave("SCP_MCP_distribution.png", p, width = 10, height = 7, dpi = 300, bg = "white")

# Create a summary table
cat("\n=============================================\n")
cat("SUMMARY TABLE: SCP AND MCP PERCENTAGES\n")
cat("=============================================\n\n")

summary_df <- data.frame(
  Country = data$Country,
  SCP_Count = data$SCP,
  SCP_Percent = round(data$SCP_percent, 1),
  MCP_Percent = data$MCP_percent,
  Total_Percent = round(data$SCP_percent + data$MCP_percent, 1)
)

print(summary_df)

# Alternative: Create a stacked bar chart
p_stacked <- ggplot(plot_data, aes(x = Country, y = Percentage, fill = Type)) +
  geom_bar(stat = "identity", width = 0.7) +
  coord_flip() +
  scale_fill_manual(values = colors, labels = c("SCP (%)", "MCP (%)")) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 20)) +
  labs(
    x = "",
    y = "Percentage (%)",
    title = "SCP and MCP Distribution (Stacked)",
    fill = ""
  ) +
  theme_minimal() +
  theme(
    legend.position = "top",
    panel.grid.major.y = element_blank(),
    axis.text.y = element_text(face = "bold")
  )

print(p_stacked)









# ============================================================================
# SCP AND MCP VISUALIZATION - TITLE REMOVED VERSION
# ============================================================================

# Load required libraries
library(ggplot2)
library(dplyr)
library(tidyr)

# ----------------------------------------------------------------------------
# 1. DATA PREPARATION
# ----------------------------------------------------------------------------

# Your data
data <- data.frame(
  Country = c("USA", "CHINA", "CANADA", "UNITED KINGDOM", "ITALY", 
              "GERMANY", "JAPAN", "AUSTRALIA", "FRANCE", "SWITZERLAND"),
  SCP = c(510, 146, 58, 40, 41, 36, 36, 35, 23, 21),
  MCP_percent = c(10.1, 8.8, 18.3, 31, 28.1, 23.4, 5.3, 2.8, 36.1, 22.2)
)

# Calculate SCP percentage
data$SCP_percent <- 100 - data$MCP_percent
data$SCP_percent <- round(data$SCP_percent, 1)  # Round to 1 decimal place

# Display the calculated percentages
cat("SCP and MCP Percentages for All Countries:\n")
cat("-------------------------------------------\n")
print(data[, c("Country", "SCP_percent", "MCP_percent")])
cat("\n")

# ----------------------------------------------------------------------------
# 2. DATA TRANSFORMATION
# ----------------------------------------------------------------------------

# Prepare data for plotting
plot_data <- data %>%
  pivot_longer(
    cols = c("SCP_percent", "MCP_percent"),
    names_to = "Type",
    values_to = "Percentage"
  ) %>%
  mutate(
    Type = factor(Type, levels = c("SCP_percent", "MCP_percent")),
    Country = factor(Country, levels = rev(c("USA", "CHINA", "CANADA", "UNITED KINGDOM", "ITALY", 
                                             "GERMANY", "JAPAN", "AUSTRALIA", "FRANCE", "SWITZERLAND")))
  )

# ----------------------------------------------------------------------------
# 3. COLOR DEFINITIONS
# ----------------------------------------------------------------------------

# Define colors (blue for SCP, orange for MCP)
colors <- c("SCP_percent" = "#1f77b4",  # Blue
            "MCP_percent" = "#ff7f0e")  # Orange

# ----------------------------------------------------------------------------
# 4. CREATE THE MAIN PLOT (WITHOUT TITLE)
# ----------------------------------------------------------------------------

# Create the plot WITHOUT title
p <- ggplot(plot_data, aes(x = Country, y = Percentage, fill = Type)) +
  geom_bar(stat = "identity", 
           position = position_dodge(width = 0.8),
           width = 0.7) +
  coord_flip() +
  
  # Colors and labels
  scale_fill_manual(
    name = "",
    values = colors,
    labels = c("SCP (%)", "MCP (%)")
  ) +
  
  # Y-axis settings
  scale_y_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, 20),
    expand = expansion(mult = c(0, 0.02))
  ) +
  
  # Labels (title removed as requested)
  labs(
    x = "",
    y = "Percentage (%)",
    caption = "SCP: Single Country Publications | MCP: Multiple Country Publications"
  ) +
  
  # Theme customization (adjusted to remove title space)
  theme_minimal(base_size = 12) +
  theme(
    # Remove vertical grid lines
    panel.grid.major.y = element_blank(),
    panel.grid.minor.y = element_blank(),
    
    # Keep horizontal grid lines
    panel.grid.major.x = element_line(color = "grey90"),
    panel.grid.minor.x = element_blank(),
    
    # Axis styling
    axis.line.x = element_line(color = "black", size = 0.5),
    axis.ticks.x = element_line(color = "black", size = 0.5),
    
    # Legend at the top
    legend.position = "top",
    legend.justification = "left",
    legend.margin = margin(b = 5),
    
    # Remove title styling (since no title)
    plot.title = element_blank(),
    
    # Country labels
    axis.text.y = element_text(face = "bold", 
                               size = 11,
                               color = "black",
                               margin = margin(r = 10)),
    
    # Percentage labels
    axis.text.x = element_text(color = "black", size = 10),
    
    # Y-axis title
    axis.title.x = element_text(margin = margin(t = 10, b = 5)),
    
    # Caption
    plot.caption = element_text(hjust = 0, 
                                size = 9, 
                                color = "gray50", 
                                margin = margin(t = 10)),
    
    # Adjust plot margins to remove space for title
    plot.margin = margin(10, 20, 20, 20)  # Reduced top margin
  ) +
  
  # Ensure legend order
  guides(fill = guide_legend(reverse = FALSE))

# Display the plot
print(p)

# ----------------------------------------------------------------------------
# 5. SAVE THE PLOT
# ----------------------------------------------------------------------------

# Save the plot
ggsave("SCP_MCP_distribution_no_title.png", p, width = 10, height = 7, dpi = 300, bg = "white")
cat("\nPlot saved as: SCP_MCP_distribution_no_title.png\n")

# ----------------------------------------------------------------------------
# 6. DATA SUMMARY
# ----------------------------------------------------------------------------

# Create a summary table
cat("\n")
cat("=" * 50, "\n")
cat("SUMMARY TABLE: SCP AND MCP PERCENTAGES\n")
cat("=" * 50, "\n\n")

summary_df <- data.frame(
  Country = data$Country,
  SCP_Count = data$SCP,
  SCP_Percent = round(data$SCP_percent, 1),
  MCP_Percent = round(data$MCP_percent, 1),
  Total_Percent = round(data$SCP_percent + data$MCP_percent, 1)
)

print(summary_df)

# Export to CSV
write.csv(summary_df, "SCP_MCP_Summary.csv", row.names = FALSE)
cat("\nData exported to: SCP_MCP_Summary.csv\n")

# ----------------------------------------------------------------------------
# 7. OPTIONAL: SIMPLIFIED VERSION (CLOSER TO REFERENCE IMAGE)
# ----------------------------------------------------------------------------

# Optional: Create a version even closer to your reference image
p_simple <- ggplot(plot_data, aes(x = Country, y = Percentage, fill = Type)) +
  geom_bar(stat = "identity", 
           position = position_dodge(width = 0.8),
           width = 0.7,
           color = "white",  # Add white border between bars
           size = 0.2) +
  coord_flip() +
  scale_fill_manual(values = colors, labels = c("SCP (%)", "MCP (%)")) +
  scale_y_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, 20),
    expand = expansion(mult = c(0, 0.02))
  ) +
  labs(x = "", y = "Percentage (%)") +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.major.x = element_line(color = "grey90"),
    axis.text.y = element_text(face = "bold", size = 11),
    axis.text.x = element_text(size = 10),
    axis.title.x = element_text(margin = margin(t = 10)),
    legend.position = "top",
    legend.justification = "left",
    legend.margin = margin(b = 5),
    plot.margin = margin(10, 20, 10, 20)
  ) +
  guides(fill = guide_legend(reverse = FALSE))

print(p_simple)

# Save the simplified version
ggsave("SCP_MCP_simple.png", p_simple, width = 10, height = 7, dpi = 300, bg = "white")
cat("Simplified plot saved as: SCP_MCP_simple.png\n")

# ----------------------------------------------------------------------------
# 8. DISPLAY KEY STATISTICS
# ----------------------------------------------------------------------------

cat("\n")
cat("=" * 50, "\n")
cat("KEY STATISTICS\n")
cat("=" * 50, "\n")

# Calculate averages
avg_scp <- mean(summary_df$SCP_Percent)
avg_mcp <- mean(summary_df$MCP_Percent)

cat(sprintf("\nAverage SCP%%: %.1f%%\n", avg_scp))
cat(sprintf("Average MCP%%: %.1f%%\n", avg_mcp))

# Find extremes
max_scp <- summary_df[which.max(summary_df$SCP_Percent), ]
max_mcp <- summary_df[which.max(summary_df$MCP_Percent), ]

cat(sprintf("\nHighest SCP%%: %s (%.1f%%)\n", max_scp$Country, max_scp$SCP_Percent))
cat(sprintf("Highest MCP%%: %s (%.1f%%)\n", max_mcp$Country, max_mcp$MCP_Percent))








# Load required libraries
library(ggplot2)
library(dplyr)
library(tidyr)

# Your exact data
data <- data.frame(
  Country = c("USA", "CHINA", "CANADA", "UNITED KINGDOM", "ITALY", 
              "GERMANY", "JAPAN", "AUSTRALIA", "FRANCE", "SWITZERLAND"),
  SCP = c(510, 146, 58, 40, 41, 36, 36, 35, 23, 21),
  MCP_percent = c(10.1, 8.8, 18.3, 31, 28.1, 23.4, 5.3, 2.8, 36.1, 22.2)
)

# Calculate SCP percentage
data$SCP_percent <- 100 - data$MCP_percent

# Prepare data for plotting
plot_data <- data %>%
  pivot_longer(
    cols = c("SCP_percent", "MCP_percent"),
    names_to = "Type",
    values_to = "Percentage"
  ) %>%
  mutate(
    Type = factor(Type, levels = c("SCP_percent", "MCP_percent")),
    # Order countries as in your image (USA at top)
    Country = factor(Country, levels = rev(c("USA", "CHINA", "CANADA", 
                                             "UNITED KINGDOM", "ITALY",
                                             "GERMANY", "JAPAN",
                                             "AUSTRALIA", "FRANCE",
                                             "SWITZERLAND")))
  )

# Colors exactly like your image
colors <- c("SCP_percent" = "#1f77b4",  # Blue
            "MCP_percent" = "#ff7f0e")  # Orange

# Create EXACT figure like your reference image
ggplot(plot_data, aes(x = Country, y = Percentage, fill = Type)) +
  geom_bar(stat = "identity", 
           position = position_dodge(width = 0.8),
           width = 0.7) +
  coord_flip() +
  scale_fill_manual(values = colors) +
  scale_y_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, 20),
    expand = c(0, 0)
  ) +
  labs(x = NULL, y = "Percentage (%)") +
  theme_minimal() +
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.major.x = element_line(color = "grey90"),
    axis.text.y = element_text(size = 11, color = "black"),
    axis.text.x = element_text(size = 10, color = "black"),
    axis.title.x = element_text(margin = margin(t = 10)),
    legend.position = "none"
  ) +
  # Add text labels at top like your image
  annotate("text", x = 10.7, y = 85, label = "SCP (%)", 
           color = "#1f77b4", size = 4, fontface = "bold", hjust = 0) +
  annotate("text", x = 10.7, y = 65, label = "MCP (%)", 
           color = "#ff7f0e", size = 4, fontface = "bold", hjust = 0)

# Save the figure
ggsave("SCP_MCP_figure_exact.png", width = 10, height = 7, dpi = 300, bg = "white")





# Modify country names to match your image exactly
data <- data.frame(
  Country = c("USA", "CHINA", "CANADA", "UK", "ITALY", 
              "GERMANY", "JAPAN", "AUSTRALIA", "FRANCE", "SWITZERLAND"),
  SCP = c(510, 146, 58, 40, 41, 36, 36, 35, 23, 21),
  MCP_percent = c(10.1, 8.8, 18.3, 31, 28.1, 23.4, 5.3, 2.8, 36.1, 22.2)
)

# Then use this order in the factor:
Country = factor(Country, levels = rev(c("USA", "CHINA", "CANADA", "UK", "ITALY",
                                         "GERMANY", "JAPAN", "AUSTRALIA", "FRANCE",
                                         "SWITZERLAND")))








# Load required libraries
library(ggplot2)
library(dplyr)
library(tidyr)

# Your data
data <- data.frame(
  Country = c("USA", "CHINA", "CANADA", "UNITED KINGDOM", "ITALY", 
              "GERMANY", "JAPAN", "AUSTRALIA", "FRANCE", "SWITZERLAND"),
  SCP = c(510, 146, 58, 40, 41, 36, 36, 35, 23, 21),
  MCP_percent = c(10.1, 8.8, 18.3, 31, 28.1, 23.4, 5.3, 2.8, 36.1, 22.2)
)

# Calculate SCP percentage (assuming total = SCP + MCP, so SCP% = 100 - MCP%)
data$SCP_percent <- 100 - data$MCP_percent

# Prepare data for plotting - create a long format
plot_data <- data %>%
  pivot_longer(
    cols = c("SCP_percent", "MCP_percent"),
    names_to = "Type",
    values_to = "Percentage"
  ) %>%
  mutate(
    Type = factor(Type, levels = c("SCP_percent", "MCP_percent")),
    # Order countries based on total SCP count
    Country = factor(Country, levels = rev(c("USA", "CHINA", "CANADA", "UNITED KINGDOM", "ITALY", 
                                             "GERMANY", "JAPAN", "AUSTRALIA", "FRANCE", "SWITZERLAND")))
  )

# Define colors
colors <- c("SCP_percent" = "#1f77b4",  # Blue
            "MCP_percent" = "#ff7f0e")  # Orange

# Create the plot with the new title
p <- ggplot(plot_data, aes(x = Country, y = Percentage, fill = Type)) +
  geom_bar(stat = "identity", 
           position = position_dodge(width = 0.8),
           width = 0.7) +
  coord_flip() +
  
  # Use the defined colors
  scale_fill_manual(
    name = "",
    values = colors,
    labels = c("SCP (%)", "MCP (%)")
  ) +
  
  # Set y-axis from 0 to 100
  scale_y_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, 20),
    expand = expansion(mult = c(0, 0.02))
  ) +
  
  # Add labels (new title)
  labs(
    x = "",
    y = "Percentage (%)",
    title = "SCP and MCP DISTRIBUTION COUNTRY",  # New title
    caption = "SCP: Single Country Publications | MCP: Multiple Country Publications"
  ) +
  
  # Customize theme
  theme_minimal(base_size = 12) +
  theme(
    # Remove vertical grid lines
    panel.grid.major.y = element_blank(),
    panel.grid.minor.y = element_blank(),
    
    # Keep horizontal grid lines
    panel.grid.major.x = element_line(color = "grey90"),
    panel.grid.minor.x = element_blank(),
    
    # Style for axis
    axis.line.x = element_line(color = "black", size = 0.5),
    axis.ticks.x = element_line(color = "black", size = 0.5),
    
    # Legend at the top
    legend.position = "top",
    legend.justification = "left",
    legend.margin = margin(b = 5),
    
    # Title styling
    plot.title = element_text(hjust = 0.5, 
                              face = "bold", 
                              size = 14,
                              margin = margin(b = 10)),
    
    # Country labels
    axis.text.y = element_text(face = "bold", 
                               size = 11,
                               color = "black",
                               margin = margin(r = 10)),
    
    # Percentage labels
    axis.text.x = element_text(color = "black", size = 10),
    
    # Y-axis title
    axis.title.x = element_text(margin = margin(t = 10, b = 5)),
    
    # Caption
    plot.caption = element_text(hjust = 0, 
                                size = 9, 
                                color = "gray50", 
                                margin = margin(t = 10)),
    
    # Plot margins
    plot.margin = margin(20, 20, 20, 20)
  ) +
  
  # Ensure legend order
  guides(fill = guide_legend(reverse = FALSE))

# Display the plot
print(p)

# Save the plot
ggsave("SCP_MCP_distribution.png", p, width = 10, height = 7, dpi = 300, bg = "white")

# Create a summary table
cat("\n=============================================\n")
cat("SUMMARY TABLE: SCP AND MCP PERCENTAGES\n")
cat("=============================================\n\n")

summary_df <- data.frame(
  Country = data$Country,
  SCP_Count = data$SCP,
  SCP_Percent = round(data$SCP_percent, 1),
  MCP_Percent = data$MCP_percent,
  Total_Percent = round(data$SCP_percent + data$MCP_percent, 1)
)

print(summary_df)

# Alternative: Create a stacked bar chart
p_stacked <- ggplot(plot_data, aes(x = Country, y = Percentage, fill = Type)) +
  geom_bar(stat = "identity", width = 0.7) +
  coord_flip() +
  scale_fill_manual(values = colors, labels = c("SCP (%)", "MCP (%)")) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 20)) +
  labs(
    x = "",
    y = "Percentage (%)",
    title = "SCP and MCP Distribution (Stacked)",
    fill = ""
  ) +
  theme_minimal() +
  theme(
    legend.position = "top",
    panel.grid.major.y = element_blank(),
    axis.text.y = element_text(face = "bold")
  )

print(p_stacked)









# Load required libraries
library(ggplot2)
library(dplyr)
library(tidyr)

# Your data
data <- data.frame(
  Country = c("USA", "CHINA", "CANADA", "UNITED KINGDOM", "ITALY", 
              "GERMANY", "JAPAN", "AUSTRALIA", "FRANCE", "SWITZERLAND"),
  SCP = c(510, 146, 58, 40, 41, 36, 36, 35, 23, 21),
  MCP_percent = c(10.1, 8.8, 18.3, 31, 28.1, 23.4, 5.3, 2.8, 36.1, 22.2)
)

# Calculate SCP percentage (assuming total = SCP + MCP, so SCP% = 100 - MCP%)
data$SCP_percent <- 100 - data$MCP_percent

# Prepare data for plotting - create a long format
plot_data <- data %>%
  pivot_longer(
    cols = c("SCP_percent", "MCP_percent"),
    names_to = "Type",
    values_to = "Percentage"
  ) %>%
  mutate(
    Type = factor(Type, levels = c("SCP_percent", "MCP_percent")),
    # Order countries based on total SCP count
    Country = factor(Country, levels = rev(c("USA", "CHINA", "CANADA", "UNITED KINGDOM", "ITALY", 
                                             "GERMANY", "JAPAN", "AUSTRALIA", "FRANCE", "SWITZERLAND")))
  )

# Define colors
colors <- c("SCP_percent" = "#1f77b4",  # Blue
            "MCP_percent" = "#ff7f0e")  # Orange

# Create the plot with the new title
p <- ggplot(plot_data, aes(x = Country, y = Percentage, fill = Type)) +
  geom_bar(stat = "identity", 
           position = position_dodge(width = 0.8),
           width = 0.7) +
  coord_flip() +
  
  # Use the defined colors
  scale_fill_manual(
    name = "",
    values = colors,
    labels = c("SCP (%)", "MCP (%)")
  ) +
  
  # Set y-axis from 0 to 100
  scale_y_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, 20),
    expand = expansion(mult = c(0, 0.02))
  ) +
  
  # Add labels (new title)
  labs(
    x = "",
    y = "Percentage (%)",
    title = "SCP and MCP DISTRIBUTION COUNTRY",  # New title
    caption = "SCP: Single Country Publications | MCP: Multiple Country Publications"
  ) +
  
  # Customize theme
  theme_minimal(base_size = 12) +
  theme(
    # Remove vertical grid lines
    panel.grid.major.y = element_blank(),
    panel.grid.minor.y = element_blank(),
    
    # Keep horizontal grid lines
    panel.grid.major.x = element_line(color = "grey90"),
    panel.grid.minor.x = element_blank(),
    
    # Style for axis
    axis.line.x = element_line(color = "black", size = 0.5),
    axis.ticks.x = element_line(color = "black", size = 0.5),
    
    # Legend at the top
    legend.position = "top",
    legend.justification = "left",
    legend.margin = margin(b = 5),
    
    # Title styling
    plot.title = element_text(hjust = 0.5, 
                              face = "bold", 
                              size = 14,
                              margin = margin(b = 10)),
    
    # Country labels
    axis.text.y = element_text(face = "bold", 
                               size = 11,
                               color = "black",
                               margin = margin(r = 10)),
    
    # Percentage labels
    axis.text.x = element_text(color = "black", size = 10),
    
    # Y-axis title
    axis.title.x = element_text(margin = margin(t = 10, b = 5)),
    
    # Caption
    plot.caption = element_text(hjust = 0, 
                                size = 9, 
                                color = "gray50", 
                                margin = margin(t = 10)),
    
    # Plot margins
    plot.margin = margin(20, 20, 20, 20)
  ) +
  
  # Ensure legend order
  guides(fill = guide_legend(reverse = FALSE))

# Display the plot
print(p)

# Save the plot
ggsave("SCP_MCP_distribution.png", p, width = 10, height = 7, dpi = 300, bg = "white")

# Create a summary table
cat("\n=============================================\n")
cat("SUMMARY TABLE: SCP AND MCP PERCENTAGES\n")
cat("=============================================\n\n")

summary_df <- data.frame(
  Country = data$Country,
  SCP_Count = data$SCP,
  SCP_Percent = round(data$SCP_percent, 1),
  MCP_Percent = data$MCP_percent,
  Total_Percent = round(data$SCP_percent + data$MCP_percent, 1)
)

print(summary_df)

# Alternative: Create a stacked bar chart
p_stacked <- ggplot(plot_data, aes(x = Country, y = Percentage, fill = Type)) +
  geom_bar(stat = "identity", width = 0.7) +
  coord_flip() +
  scale_fill_manual(values = colors, labels = c("SCP (%)", "MCP (%)")) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 20)) +
  labs(
    x = "",
    y = "Percentage (%)",
    title = "SCP and MCP Distribution (Stacked)",
    fill = ""
  ) +
  theme_minimal() +
  theme(
    legend.position = "top",
    panel.grid.major.y = element_blank(),
    axis.text.y = element_text(face = "bold")
  )

print(p_stacked)







# Modify country names to match your image exactly
data <- data.frame(
  Country = c("USA", "CHINA", "CANADA", "UK", "ITALY", 
              "GERMANY", "JAPAN", "AUSTRALIA", "FRANCE", "SWITZERLAND"),
  SCP = c(510, 146, 58, 40, 41, 36, 36, 35, 23, 21),
  MCP_percent = c(10.1, 8.8, 18.3, 31, 28.1, 23.4, 5.3, 2.8, 36.1, 22.2)
)

# Then use this order in the factor:
Country = factor(Country, levels = rev(c("USA", "CHINA", "CANADA", "UK", "ITALY",
                                         "GERMANY", "JAPAN", "AUSTRALIA", "FRANCE",
                                         "SWITZERLAND")))















# Load required libraries
library(ggplot2)
library(dplyr)
library(tidyr)

# Your data
data <- data.frame(
  Country = c("USA", "CHINA", "CANADA", "UNITED KINGDOM", "ITALY", 
              "GERMANY", "JAPAN", "AUSTRALIA", "FRANCE", "SWITZERLAND"),
  SCP = c(510, 146, 58, 40, 41, 36, 36, 35, 23, 21),
  MCP_percent = c(10.1, 8.8, 18.3, 31, 28.1, 23.4, 5.3, 2.8, 36.1, 22.2)
)

# Calculate SCP percentage (assuming total = SCP + MCP, so SCP% = 100 - MCP%)
data$SCP_percent <- 100 - data$MCP_percent

# Prepare data for plotting - create a long format
plot_data <- data %>%
  pivot_longer(
    cols = c("SCP_percent", "MCP_percent"),
    names_to = "Type",
    values_to = "Percentage"
  ) %>%
  mutate(
    Type = factor(Type, levels = c("SCP_percent", "MCP_percent")),
    # Order countries based on total SCP count
    Country = factor(Country, levels = rev(c("USA", "CHINA", "CANADA", "UNITED KINGDOM", "ITALY", 
                                             "GERMANY", "JAPAN", "AUSTRALIA", "FRANCE", "SWITZERLAND")))
  )

# Define colors
colors <- c("SCP_percent" = "#1f77b4",  # Blue
            "MCP_percent" = "#ff7f0e")  # Orange

# Create the plot with no title
p <- ggplot(plot_data, aes(x = Country, y = Percentage, fill = Type)) +
  geom_bar(stat = "identity", 
           position = position_dodge(width = 0.8),
           width = 0.7) +
  coord_flip() +
  
  # Use the defined colors
  scale_fill_manual(
    name = "",
    values = colors,
    labels = c("SCP (%)", "MCP (%)")
  ) +
  
  # Set y-axis from 0 to 100
  scale_y_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, 20),
    expand = expansion(mult = c(0, 0.02))
  ) +
  
  # Remove the title
  labs(
    x = "",
    y = "Percentage (%)",
    caption = "SCP: Single Country Publications | MCP: Multiple Country Publications"
  ) +
  
  # Customize theme
  theme_minimal(base_size = 12) +
  theme(
    # Remove vertical grid lines
    panel.grid.major.y = element_blank(),
    panel.grid.minor.y = element_blank(),
    
    # Keep horizontal grid lines
    panel.grid.major.x = element_line(color = "grey90"),
    panel.grid.minor.x = element_blank(),
    
    # Style for axis
    axis.line.x = element_line(color = "black", size = 0.5),
    axis.ticks.x = element_line(color = "black", size = 0.5),
    
    # Legend at the top
    legend.position = "top",
    legend.justification = "left",
    legend.margin = margin(b = 5),
    
    # Title styling (removed title)
    plot.title = element_blank(),  # This removes the title
    
    # Country labels
    axis.text.y = element_text(face = "bold", 
                               size = 11,
                               color = "black",
                               margin = margin(r = 10)),
    
    # Percentage labels
    axis.text.x = element_text(color = "black", size = 10),
    
    # Y-axis title
    axis.title.x = element_text(margin = margin(t = 10, b = 5)),
    
    # Caption
    plot.caption = element_text(hjust = 0, 
                                size = 9, 
                                color = "gray50", 
                                margin = margin(t = 10)),
    
    # Plot margins
    plot.margin = margin(20, 20, 20, 20)
  ) +
  
  # Ensure legend order
  guides(fill = guide_legend(reverse = FALSE))

# Display the plot
print(p)

# Save the plot
ggsave("SCP_MCP_distribution.png", p, width = 10, height = 7, dpi = 300, bg = "white")

# Create a summary table
cat("\n=============================================\n")
cat("SUMMARY TABLE: SCP AND MCP PERCENTAGES\n")
cat("=============================================\n\n")

summary_df <- data.frame(
  Country = data$Country,
  SCP_Count = data$SCP,
  SCP_Percent = round(data$SCP_percent, 1),
  MCP_Percent = data$MCP_percent,
  Total_Percent = round(data$SCP_percent + data$MCP_percent, 1)
)

print(summary_df)

# Alternative: Create a stacked bar chart
p_stacked <- ggplot(plot_data, aes(x = Country, y = Percentage, fill = Type)) +
  geom_bar(stat = "identity", width = 0.7) +
  coord_flip() +
  scale_fill_manual(values = colors, labels = c("SCP (%)", "MCP (%)")) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 20)) +
  labs(
    x = "",
    y = "Percentage (%)",
    title = "SCP and MCP Distribution (Stacked)",
    fill = ""
  ) +
  theme_minimal() +
  theme(
    legend.position = "top",
    panel.grid.major.y = element_blank(),
    axis.text.y = element_text(face = "bold")
  )

print(p_stacked)










# Load required libraries
library(ggplot2)
library(dplyr)
library(tidyr)

# Your data
data <- data.frame(
  Country = c("USA", "CHINA", "CANADA", "UNITED KINGDOM", "ITALY", 
              "GERMANY", "JAPAN", "AUSTRALIA", "FRANCE", "SWITZERLAND"),
  SCP = c(510, 146, 58, 40, 41, 36, 36, 35, 23, 21),
  MCP_percent = c(10.1, 8.8, 18.3, 31, 28.1, 23.4, 5.3, 2.8, 36.1, 22.2)
)

# Calculate SCP percentage (assuming total = SCP + MCP, so SCP% = 100 - MCP%)
data$SCP_percent <- 100 - data$MCP_percent

# Prepare data for plotting - create a long format
plot_data <- data %>%
  pivot_longer(
    cols = c("SCP_percent", "MCP_percent"),
    names_to = "Type",
    values_to = "Percentage"
  ) %>%
  mutate(
    Type = factor(Type, levels = c("SCP_percent", "MCP_percent")),
    # Order countries based on total SCP count
    Country = factor(Country, levels = rev(c("USA", "CHINA", "CANADA", "UNITED KINGDOM", "ITALY", 
                                             "GERMANY", "JAPAN", "AUSTRALIA", "FRANCE", "SWITZERLAND")))
  )

# Define colors
colors <- c("SCP_percent" = "#1f77b4",  # Blue
            "MCP_percent" = "#ff7f0e")  # Orange

# Create the plot with no title
p <- ggplot(plot_data, aes(x = Country, y = Percentage, fill = Type)) +
  geom_bar(stat = "identity", 
           position = position_dodge(width = 0.8),
           width = 0.7) +
  coord_flip() +
  
  # Use the defined colors
  scale_fill_manual(
    name = "",
    values = colors,
    labels = c("SCP (%)", "MCP (%)")
  ) +
  
  # Set y-axis from 0 to 100
  scale_y_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, 20),
    expand = expansion(mult = c(0, 0.02))
  ) +
  
  # Remove the title
  labs(
    x = "",
    y = "Percentage (%)",
    caption = "SCP: Single Country Publications | MCP: Multiple Country Publications"
  ) +
  
  # Customize theme
  theme_minimal(base_size = 12) +
  theme(
    # Remove vertical grid lines
    panel.grid.major.y = element_blank(),
    panel.grid.minor.y = element_blank(),
    
    # Keep horizontal grid lines
    panel.grid.major.x = element_line(color = "grey90"),
    panel.grid.minor.x = element_blank(),
    
    # Style for axis
    axis.line.x = element_line(color = "black", size = 0.5),
    axis.ticks.x = element_line(color = "black", size = 0.5),
    
    # Legend at the top
    legend.position = "top",
    legend.justification = "left",
    legend.margin = margin(b = 5),
    
    # Title styling (removed title)
    plot.title = element_blank(),  # This removes the title
    
    # Country labels
    axis.text.y = element_text(face = "bold", 
                               size = 11,
                               color = "black",
                               margin = margin(r = 10)),
    
    # Percentage labels
    axis.text.x = element_text(color = "black", size = 10),
    
    # Y-axis title
    axis.title.x = element_text(margin = margin(t = 10, b = 5)),
    
    # Caption
    plot.caption = element_text(hjust = 0, 
                                size = 9, 
                                color = "gray50", 
                                margin = margin(t = 10)),
    
    # Plot margins
    plot.margin = margin(20, 20, 20, 20)
  ) +
  
  # Ensure legend order
  guides(fill = guide_legend(reverse = FALSE))

# Display the plot
print(p)

# Save the plot
ggsave("SCP_MCP_distribution.png", p, width = 10, height = 7, dpi = 300, bg = "white")

# Create a summary table
cat("\n=============================================\n")
cat("SUMMARY TABLE: SCP AND MCP PERCENTAGES\n")
cat("=============================================\n\n")

summary_df <- data.frame(
  Country = data$Country,
  SCP_Count = data$SCP,
  SCP_Percent = round(data$SCP_percent, 1),
  MCP_Percent = data$MCP_percent,
  Total_Percent = round(data$SCP_percent + data$MCP_percent, 1)
)

print(summary_df)

# Alternative: Create a stacked bar chart
p_stacked <- ggplot(plot_data, aes(x = Country, y = Percentage, fill = Type)) +
  geom_bar(stat = "identity", width = 0.7) +
  coord_flip() +
  scale_fill_manual(values = colors, labels = c("SCP (%)", "MCP (%)")) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 20)) +
  labs(
    x = "",
    y = "Percentage (%)",
    title = "SCP and MCP Distribution (Stacked)",
    fill = ""
  ) +
  theme_minimal() +
  theme(
    legend.position = "top",
    panel.grid.major.y = element_blank(),
    axis.text.y = element_text(face = "bold")
  )

print(p_stacked)



















# Load required libraries
library(ggplot2)
library(dplyr)
library(tidyr)

# Your data
data <- data.frame(
  Country = c("USA", "CHINA", "CANADA", "UNITED KINGDOM", "ITALY", 
              "GERMANY", "JAPAN", "AUSTRALIA", "FRANCE", "SWITZERLAND"),
  SCP = c(510, 146, 58, 40, 41, 36, 36, 35, 23, 21),
  MCP_percent = c(10.1, 8.8, 18.3, 31, 28.1, 23.4, 5.3, 2.8, 36.1, 22.2)
)

# Calculate SCP percentage (assuming total = SCP + MCP, so SCP% = 100 - MCP%)
data$SCP_percent <- 100 - data$MCP_percent

# Prepare data for plotting - create a long format
plot_data <- data %>%
  pivot_longer(
    cols = c("SCP_percent", "MCP_percent"),
    names_to = "Type",
    values_to = "Percentage"
  ) %>%
  mutate(
    Type = factor(Type, levels = c("SCP_percent", "MCP_percent")),
    # Order countries based on total SCP count
    Country = factor(Country, levels = rev(c("USA", "CHINA", "CANADA", "UNITED KINGDOM", "ITALY", 
                                             "GERMANY", "JAPAN", "AUSTRALIA", "FRANCE", "SWITZERLAND")))
  )

# Define colors
colors <- c("SCP_percent" = "#1f77b4",  # Blue
            "MCP_percent" = "#ff7f0e")  # Orange

# Create the plot with no title
p <- ggplot(plot_data, aes(x = Country, y = Percentage, fill = Type)) +
  geom_bar(stat = "identity", 
           position = position_dodge(width = 0.8),
           width = 0.7) +
  coord_flip() +
  
  # Use the defined colors
  scale_fill_manual(
    name = "",
    values = colors,
    labels = c("SCP (%)", "MCP (%)")
  ) +
  
  # Set y-axis from 0 to 100
  scale_y_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, 20),
    expand = expansion(mult = c(0, 0.02))
  ) +
  
  # Remove the title
  labs(
    x = "",
    y = "Percentage (%)",
    caption = "SCP: Single Country Publications | MCP: Multiple Country Publications"
  ) +
  
  # Customize theme
  theme_minimal(base_size = 12) +
  theme(
    # Remove vertical grid lines
    panel.grid.major.y = element_blank(),
    panel.grid.minor.y = element_blank(),
    
    # Keep horizontal grid lines
    panel.grid.major.x = element_line(color = "grey90"),
    panel.grid.minor.x = element_blank(),
    
    # Style for axis
    axis.line.x = element_line(color = "black", size = 0.5),
    axis.ticks.x = element_line(color = "black", size = 0.5),
    
    # Legend at the top
    legend.position = "top",
    legend.justification = "left",
    legend.margin = margin(b = 5),
    
    # Title styling (removed title)
    plot.title = element_blank(),  # This removes the title
    
    # Country labels
    axis.text.y = element_text(face = "bold", 
                               size = 11,
                               color = "black",
                               margin = margin(r = 10)),
    
    # Percentage labels
    axis.text.x = element_text(color = "black", size = 10),
    
    # Y-axis title
    axis.title.x = element_text(margin = margin(t = 10, b = 5)),
    
    # Caption
    plot.caption = element_text(hjust = 0, 
                                size = 9, 
                                color = "gray50", 
                                margin = margin(t = 10)),
    
    # Plot margins
    plot.margin = margin(20, 20, 20, 20)
  ) +
  
  # Ensure legend order
  guides(fill = guide_legend(reverse = FALSE))

# Display the plot
print(p)

# Save the plot
ggsave("SCP_MCP_distribution.png", p, width = 10, height = 7, dpi = 300, bg = "white")

# Create a summary table
cat("\n=============================================\n")
cat("SUMMARY TABLE: SCP AND MCP PERCENTAGES\n")
cat("=============================================\n\n")

summary_df <- data.frame(
  Country = data$Country,
  SCP_Count = data$SCP,
  SCP_Percent = round(data$SCP_percent, 1),
  MCP_Percent = data$MCP_percent,
  Total_Percent = round(data$SCP_percent + data$MCP_percent, 1)
)

print(summary_df)

# Alternative: Create a stacked bar chart
p_stacked <- ggplot(plot_data, aes(x = Country, y = Percentage, fill = Type)) +
  geom_bar(stat = "identity", width = 0.7) +
  coord_flip() +
  scale_fill_manual(values = colors, labels = c("SCP (%)", "MCP (%)")) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 20)) +
  labs(
    x = "",
    y = "Percentage (%)",
    title = "SCP and MCP Distribution (Stacked)",
    fill = ""
  ) +
  theme_minimal() +
  theme(
    legend.position = "top",
    panel.grid.major.y = element_blank(),
    axis.text.y = element_text(face = "bold")
  )

print(p_stacked)












# Load required libraries
library(ggplot2)
library(dplyr)
library(tidyr)

# Your data
data <- data.frame(
  Country = c("USA", "CHINA", "CANADA", "UNITED KINGDOM", "ITALY", 
              "GERMANY", "JAPAN", "AUSTRALIA", "FRANCE", "SWITZERLAND"),
  SCP = c(510, 146, 58, 40, 41, 36, 36, 35, 23, 21),
  MCP_percent = c(10.1, 8.8, 18.3, 31, 28.1, 23.4, 5.3, 2.8, 36.1, 22.2)
)

# Calculate SCP percentage (assuming total = SCP + MCP, so SCP% = 100 - MCP%)
data$SCP_percent <- 100 - data$MCP_percent

# Prepare data for plotting - create a long format
plot_data <- data %>%
  pivot_longer(
    cols = c("SCP_percent", "MCP_percent"),
    names_to = "Type",
    values_to = "Percentage"
  ) %>%
  mutate(
    Type = factor(Type, levels = c("SCP_percent", "MCP_percent")),
    # Order countries based on total SCP count
    Country = factor(Country, levels = rev(c("USA", "CHINA", "CANADA", "UNITED KINGDOM", "ITALY", 
                                             "GERMANY", "JAPAN", "AUSTRALIA", "FRANCE", "SWITZERLAND")))
  )

# Define colors
colors <- c("SCP_percent" = "#1f77b4",  # Blue
            "MCP_percent" = "#ff7f0e")  # Orange

# Create the plot with the updated title and font size
p <- ggplot(plot_data, aes(x = Country, y = Percentage, fill = Type)) +
  geom_bar(stat = "identity", 
           position = position_dodge(width = 0.8),
           width = 0.7) +
  coord_flip() +
  
  # Use the defined colors
  scale_fill_manual(
    name = "",
    values = colors,
    labels = c("SCP (%)", "MCP (%)")
  ) +
  
  # Set y-axis from 0 to 100
  scale_y_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, 20),
    expand = expansion(mult = c(0, 0.02))
  ) +
  
  # Add labels (removed title)
  labs(
    x = "",
    y = "Percentage (%)",
    caption = "SCP: Single Country Publications | MCP: Multiple Country Publications"
  ) +
  
  # Customize theme
  theme_minimal(base_size = 22) +  # Increased base font size to 22
  theme(
    # Remove vertical grid lines
    panel.grid.major.y = element_blank(),
    panel.grid.minor.y = element_blank(),
    
    # Keep horizontal grid lines
    panel.grid.major.x = element_line(color = "grey90"),
    panel.grid.minor.x = element_blank(),
    
    # Style for axis
    axis.line.x = element_line(color = "black", size = 0.5),
    axis.ticks.x = element_line(color = "black", size = 0.5),
    
    # Legend at the top
    legend.position = "top",
    legend.justification = "left",
    legend.margin = margin(b = 5),
    
    # Title styling (removed title)
    plot.title = element_blank(),  # This removes the title
    
    # Country labels
    axis.text.y = element_text(face = "bold", 
                               size = 22,  # Set font size to 22
                               color = "black",
                               margin = margin(r = 10)),
    
    # Percentage labels
    axis.text.x = element_text(color = "black", size = 22),  # Font size 22 for percentage labels
    
    # Y-axis title
    axis.title.x = element_text(margin = margin(t = 10, b = 5)),
    
    # Caption
    plot.caption = element_text(hjust = 0, 
                                size = 22,  # Increase caption font size
                                color = "gray50", 
                                margin = margin(t = 10)),
    
    # Plot margins
    plot.margin = margin(20, 20, 20, 20),
    
    # Border customization for the plot
    panel.border = element_rect(color = "black", size = 1),
    
    # Use capitalized Arial font for all text
    text = element_text(family = "Arial", face = "bold", size = 22)
  ) +
  
  # Ensure legend order
  guides(fill = guide_legend(reverse = FALSE))

# Display the plot
print(p)

# Save the plot
ggsave("SCP_MCP_distribution.png", p, width = 10, height = 7, dpi = 300, bg = "white")

# Create a summary table
cat("\n=============================================\n")
cat("SUMMARY TABLE: SCP AND MCP PERCENTAGES\n")
cat("=============================================\n\n")

summary_df <- data.frame(
  Country = data$Country,
  SCP_Count = data$SCP,
  SCP_Percent = round(data$SCP_percent, 1),
  MCP_Percent = data$MCP_percent,
  Total_Percent = round(data$SCP_percent + data$MCP_percent, 1)
)

print(summary_df)

# Alternative: Create a stacked bar chart with updated title
p_stacked <- ggplot(plot_data, aes(x = Country, y = Percentage, fill = Type)) +
  geom_bar(stat = "identity", width = 0.7) +
  coord_flip() +
  scale_fill_manual(values = colors, labels = c("SCP (%)", "MCP (%)")) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 20)) +
  labs(
    x = "",
    y = "Percentage (%)",
    title = "STACKED",  # Updated title to "Stacked"
    fill = ""
  ) +
  theme_minimal() +
  theme(
    legend.position = "top",
    panel.grid.major.y = element_blank(),
    axis.text.y = element_text(face = "bold", size = 22)  # Set font size for stacked plot
  )

print(p_stacked)









# Load required libraries
library(ggplot2)
library(dplyr)
library(tidyr)

# Your data
data <- data.frame(
  Country = c("USA", "CHINA", "CANADA", "UNITED KINGDOM", "ITALY", 
              "GERMANY", "JAPAN", "AUSTRALIA", "FRANCE", "SWITZERLAND"),
  SCP = c(510, 146, 58, 40, 41, 36, 36, 35, 23, 21),
  MCP_percent = c(10.1, 8.8, 18.3, 31, 28.1, 23.4, 5.3, 2.8, 36.1, 22.2)
)

# Calculate SCP percentage (assuming total = SCP + MCP, so SCP% = 100 - MCP%)
data$SCP_percent <- 100 - data$MCP_percent

# Prepare data for plotting - create a long format
plot_data <- data %>%
  pivot_longer(
    cols = c("SCP_percent", "MCP_percent"),
    names_to = "Type",
    values_to = "Percentage"
  ) %>%
  mutate(
    Type = factor(Type, levels = c("SCP_percent", "MCP_percent")),
    # Order countries based on total SCP count
    Country = factor(Country, levels = rev(c("USA", "CHINA", "CANADA", "UNITED KINGDOM", "ITALY", 
                                             "GERMANY", "JAPAN", "AUSTRALIA", "FRANCE", "SWITZERLAND")))
  )

# Define colors
colors <- c("SCP_percent" = "#1f77b4",  # Blue
            "MCP_percent" = "#ff7f0e")  # Orange

# Create the plot with the updated font size and title
p <- ggplot(plot_data, aes(x = Country, y = Percentage, fill = Type)) +
  geom_bar(stat = "identity", 
           position = position_dodge(width = 0.8),
           width = 0.7) +
  coord_flip() +
  
  # Use the defined colors
  scale_fill_manual(
    name = "",
    values = colors,
    labels = c("SCP (%)", "MCP (%)")
  ) +
  
  # Set y-axis from 0 to 100
  scale_y_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, 20),
    expand = expansion(mult = c(0, 0.02))
  ) +
  
  # Add labels (removed title)
  labs(
    x = "",
    y = "Percentage (%)",
    caption = "SCP: Single Country Publications | MCP: Multiple Country Publications"
  ) +
  
  # Customize theme
  theme_minimal(base_size = 20) +  # Set base font size to 20
  theme(
    # Remove vertical grid lines
    panel.grid.major.y = element_blank(),
    panel.grid.minor.y = element_blank(),
    
    # Keep horizontal grid lines
    panel.grid.major.x = element_line(color = "grey90"),
    panel.grid.minor.x = element_blank(),
    
    # Style for axis
    axis.line.x = element_line(color = "black", size = 0.5),
    axis.ticks.x = element_line(color = "black", size = 0.5),
    
    # Legend at the top
    legend.position = "top",
    legend.justification = "left",
    legend.margin = margin(b = 5),
    
    # Title styling (removed title)
    plot.title = element_blank(),  # This removes the title
    
    # Country labels
    axis.text.y = element_text(face = "bold", 
                               size = 20,  # Set font size to 20
                               color = "black",
                               margin = margin(r = 10)),
    
    # Percentage labels
    axis.text.x = element_text(color = "black", size = 20),  # Font size 20 for percentage labels
    
    # Y-axis title
    axis.title.x = element_text(margin = margin(t = 10, b = 5)),
    
    # Caption
    plot.caption = element_text(hjust = 0, 
                                size = 20,  # Increase caption font size
                                color = "gray50", 
                                margin = margin(t = 10)),
    
    # Plot margins
    plot.margin = margin(20, 20, 20, 20),
    
    # Border customization for the plot
    panel.border = element_rect(color = "black", size = 1),
    
    # Use capitalized Arial font for all text
    text = element_text(family = "Arial", face = "bold", size = 20)
  ) +
  
  # Ensure legend order
  guides(fill = guide_legend(reverse = FALSE))

# Display the plot
print(p)

# Save the plot
ggsave("SCP_MCP_distribution.png", p, width = 10, height = 7, dpi = 300, bg = "white")

# Create a summary table
cat("\n=============================================\n")
cat("SUMMARY TABLE: SCP AND MCP PERCENTAGES\n")
cat("=============================================\n\n")

summary_df <- data.frame(
  Country = data$Country,
  SCP_Count = data$SCP,
  SCP_Percent = round(data$SCP_percent, 1),
  MCP_Percent = data$MCP_percent,
  Total_Percent = round(data$SCP_percent + data$MCP_percent, 1)
)

print(summary_df)

# Alternative: Create a stacked bar chart with updated title
p_stacked <- ggplot(plot_data, aes(x = Country, y = Percentage, fill = Type)) +
  geom_bar(stat = "identity", width = 0.7) +
  coord_flip() +
  scale_fill_manual(values = colors, labels = c("SCP (%)", "MCP (%)")) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 20)) +
  labs(
    x = "",
    y = "Percentage (%)",
    title = "SCP and MCP Distribution",  # Updated title to match request
    fill = ""
  ) +
  theme_minimal() +
  theme(
    legend.position = "top",
    panel.grid.major.y = element_blank(),
    axis.text.y = element_text(face = "bold", size = 20)  # Set font size for stacked plot
  )

print(p_stacked)










# Load required libraries
library(ggplot2)
library(dplyr)
library(tidyr)

# Your data
data <- data.frame(
  Country = c("USA", "CHINA", "CANADA", "UNITED KINGDOM", "ITALY", 
              "GERMANY", "JAPAN", "AUSTRALIA", "FRANCE", "SWITZERLAND"),
  SCP = c(510, 146, 58, 40, 41, 36, 36, 35, 23, 21),
  MCP_percent = c(10.1, 8.8, 18.3, 31, 28.1, 23.4, 5.3, 2.8, 36.1, 22.2)
)

# Calculate SCP percentage (assuming total = SCP + MCP, so SCP% = 100 - MCP%)
data$SCP_percent <- 100 - data$MCP_percent

# Prepare data for plotting - create a long format
plot_data <- data %>%
  pivot_longer(
    cols = c("SCP_percent", "MCP_percent"),
    names_to = "Type",
    values_to = "Percentage"
  ) %>%
  mutate(
    Type = factor(Type, levels = c("SCP_percent", "MCP_percent")),
    # Order countries based on total SCP count
    Country = factor(Country, levels = rev(c("USA", "CHINA", "CANADA", "UNITED KINGDOM", "ITALY", 
                                             "GERMANY", "JAPAN", "AUSTRALIA", "FRANCE", "SWITZERLAND")))
  )

# Define colors
colors <- c("SCP_percent" = "#1f77b4",  # Blue
            "MCP_percent" = "#ff7f0e")  # Orange

# Create the plot with the updated font size and title
p <- ggplot(plot_data, aes(x = Country, y = Percentage, fill = Type)) +
  geom_bar(stat = "identity", 
           position = position_dodge(width = 0.8),
           width = 0.7) +
  coord_flip() +
  
  # Use the defined colors
  scale_fill_manual(
    name = "",
    values = colors,
    labels = c("SCP (%)", "MCP (%)")
  ) +
  
  # Set y-axis from 0 to 100
  scale_y_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, 20),
    expand = expansion(mult = c(0, 0.02))
  ) +
  
  # Add labels (removed title)
  labs(
    x = "",
    y = "Percentage (%)",
    caption = "SCP: Single Country Publications | MCP: Multiple Country Publications"
  ) +
  
  # Customize theme
  theme_minimal(base_size = 20) +  # Set base font size to 20
  theme(
    # Remove vertical grid lines
    panel.grid.major.y = element_blank(),
    panel.grid.minor.y = element_blank(),
    
    # Keep horizontal grid lines
    panel.grid.major.x = element_line(color = "grey90"),
    panel.grid.minor.x = element_blank(),
    
    # Style for axis
    axis.line.x = element_line(color = "black", size = 0.5),
    axis.ticks.x = element_line(color = "black", size = 0.5),
    
    # Legend at the top
    legend.position = "top",
    legend.justification = "left",
    legend.margin = margin(b = 5),
    
    # Title styling (removed title)
    plot.title = element_blank(),  # This removes the title
    
    # Country labels
    axis.text.y = element_text(face = "bold", 
                               size = 20,  # Set font size to 20
                               color = "black",
                               margin = margin(r = 10)),
    
    # Percentage labels
    axis.text.x = element_text(color = "black", size = 20),  # Font size 20 for percentage labels
    
    # Y-axis title
    axis.title.x = element_text(margin = margin(t = 10, b = 5)),
    
    # Caption
    plot.caption = element_text(hjust = 0, 
                                size = 20,  # Increase caption font size
                                color = "gray50", 
                                margin = margin(t = 10)),
    
    # Plot margins
    plot.margin = margin(20, 20, 20, 20),
    
    # Border customization for the plot
    panel.border = element_rect(color = "black", size = 1),
    
    # Use capitalized Arial font for all text
    text = element_text(family = "Arial", face = "bold", size = 20)
  ) +
  
  # Ensure legend order
  guides(fill = guide_legend(reverse = FALSE))

# Display the plot
print(p)

# Save the plot
ggsave("SCP_MCP_distribution.png", p, width = 10, height = 7, dpi = 300, bg = "white")

# Create a summary table
cat("\n=============================================\n")
cat("SUMMARY TABLE: SCP AND MCP PERCENTAGES\n")
cat("=============================================\n\n")

summary_df <- data.frame(
  Country = data$Country,
  SCP_Count = data$SCP,
  SCP_Percent = round(data$SCP_percent, 1),
  MCP_Percent = data$MCP_percent,
  Total_Percent = round(data$SCP_percent + data$MCP_percent, 1)
)

print(summary_df)

# Alternative: Create a stacked bar chart with updated title
p_stacked <- ggplot(plot_data, aes(x = Country, y = Percentage, fill = Type)) +
  geom_bar(stat = "identity", width = 0.7) +
  coord_flip() +
  scale_fill_manual(values = colors, labels = c("SCP (%)", "MCP (%)")) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 20)) +
  labs(
    x = "",
    y = "Percentage (%)",
    title = "SCP and MCP Distribution",  # Updated title to match request
    fill = ""
  ) +
  theme_minimal() +
  theme(
    legend.position = "top",
    panel.grid.major.y = element_blank(),
    axis.text.y = element_text(face = "bold", size = 20)  # Set font size for stacked plot
  )

print(p_stacked)








# Load required libraries
library(ggplot2)
library(dplyr)
library(tidyr)

# Your data
data <- data.frame(
  Country = c("USA", "CHINA", "CANADA", "UNITED KINGDOM", "ITALY", 
              "GERMANY", "JAPAN", "AUSTRALIA", "FRANCE", "SWITZERLAND"),
  SCP = c(510, 146, 58, 40, 41, 36, 36, 35, 23, 21),
  MCP_percent = c(10.1, 8.8, 18.3, 31, 28.1, 23.4, 5.3, 2.8, 36.1, 22.2)
)

# Calculate SCP percentage (assuming total = SCP + MCP, so SCP% = 100 - MCP%)
data$SCP_percent <- 100 - data$MCP_percent

# Display the calculated percentages
cat("SCP and MCP Percentages for All Countries:\n")
print(data[, c("Country", "SCP_percent", "MCP_percent")])
cat("\n")

# Prepare data for plotting - create a long format
plot_data <- data %>%
  pivot_longer(
    cols = c("SCP_percent", "MCP_percent"),
    names_to = "Type",
    values_to = "Percentage"
  ) %>%
  mutate(
    Type = factor(Type, levels = c("SCP_percent", "MCP_percent")),
    # Order countries starting from the top based on the original sequence
    Country = factor(Country, levels = c("USA", "CHINA", "CANADA", "UNITED KINGDOM", "ITALY", 
                                         "GERMANY", "JAPAN", "AUSTRALIA", "FRANCE", "SWITZERLAND"))
  )

# Define colors
colors <- c("SCP_percent" = "#1f77b4",  # Blue
            "MCP_percent" = "#ff7f0e")  # Orange

# Create the plot
p <- ggplot(plot_data, aes(x = Country, y = Percentage, fill = Type)) +
  geom_bar(stat = "identity", 
           position = position_dodge(width = 0.8),
           width = 0.7) +
  coord_flip() +
  
  # Use the defined colors
  scale_fill_manual(
    name = "",
    values = colors,
    labels = c("SCP (%)", "MCP (%)")
  ) +
  
  # Set y-axis from 0 to 100
  scale_y_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, 20),
    expand = expansion(mult = c(0, 0.02))
  ) +
  
  # Add labels
  labs(
    x = "",
    y = "Percentage (%)",
    title = "SCP and MCP Distribution by Country",
    caption = "SCP: Single Country Publications | MCP: Multiple Country Publications"
  ) +
  
  # Customize theme
  theme_minimal(base_size = 12) +
  theme(
    # Remove vertical grid lines
    panel.grid.major.y = element_blank(),
    panel.grid.minor.y = element_blank(),
    
    # Keep horizontal grid lines
    panel.grid.major.x = element_line(color = "grey90"),
    panel.grid.minor.x = element_blank(),
    
    # Style for axis
    axis.line.x = element_line(color = "black", size = 0.5),
    axis.ticks.x = element_line(color = "black", size = 0.5),
    
    # Legend at the top
    legend.position = "top",
    legend.justification = "left",
    legend.margin = margin(b = 5),
    
    # Title styling
    plot.title = element_text(hjust = 0.5, 
                              face = "bold", 
                              size = 14,
                              margin = margin(b = 10)),
    
    # Country labels
    axis.text.y = element_text(face = "bold", 
                               size = 11,
                               color = "black",
                               margin = margin(r = 10)),
    
    # Percentage labels
    axis.text.x = element_text(color = "black", size = 10),
    
    # Y-axis title
    axis.title.x = element_text(margin = margin(t = 10, b = 5)),
    
    # Caption
    plot.caption = element_text(hjust = 0, 
                                size = 9, 
                                color = "gray50", 
                                margin = margin(t = 10)),
    
    # Plot margins
    plot.margin = margin(20, 20, 20, 20)
  ) +
  
  # Ensure legend order
  guides(fill = guide_legend(reverse = FALSE))

# Display the plot
print(p)

# Save the plot
ggsave("SCP_MCP_distribution.png", p, width = 10, height = 7, dpi = 300, bg = "white")

# Create a summary table
cat("\n=============================================\n")
cat("SUMMARY TABLE: SCP AND MCP PERCENTAGES\n")
cat("=============================================\n\n")

summary_df <- data.frame(
  Country = data$Country,
  SCP_Count = data$SCP,
  SCP_Percent = round(data$SCP_percent, 1),
  MCP_Percent = data$MCP_percent,
  Total_Percent = round(data$SCP_percent + data$MCP_percent, 1)
)

print(summary_df)

# Alternative: Create a stacked bar chart
p_stacked <- ggplot(plot_data, aes(x = Country, y = Percentage, fill = Type)) +
  geom_bar(stat = "identity", width = 0.7) +
  coord_flip() +
  scale_fill_manual(values = colors, labels = c("SCP (%)", "MCP (%)")) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 20)) +
  labs(
    x = "",
    y = "Percentage (%)",
    title = "SCP and MCP Distribution (Stacked)",
    fill = ""
  ) +
  theme_minimal() +
  theme(
    legend.position = "top",
    panel.grid.major.y = element_blank(),
    axis.text.y = element_text(face = "bold")
  )

print(p_stacked)










# Load required libraries
library(ggplot2)
library(dplyr)
library(tidyr)

# Your data
data <- data.frame(
  Country = c("USA", "CHINA", "CANADA", "UNITED KINGDOM", "ITALY", 
              "GERMANY", "JAPAN", "AUSTRALIA", "FRANCE", "SWITZERLAND"),
  SCP = c(510, 146, 58, 40, 41, 36, 36, 35, 23, 21),
  MCP_percent = c(10.1, 8.8, 18.3, 31, 28.1, 23.4, 5.3, 2.8, 36.1, 22.2)
)

# Calculate SCP percentage (assuming total = SCP + MCP, so SCP% = 100 - MCP%)
data$SCP_percent <- 100 - data$MCP_percent

# Display the calculated percentages
cat("SCP and MCP Percentages for All Countries:\n")
print(data[, c("Country", "SCP_percent", "MCP_percent")])
cat("\n")

# Prepare data for plotting - create a long format
plot_data <- data %>%
  pivot_longer(
    cols = c("SCP_percent", "MCP_percent"),
    names_to = "Type",
    values_to = "Percentage"
  ) %>%
  mutate(
    Type = factor(Type, levels = c("SCP_percent", "MCP_percent")),
    # Order countries starting from the top based on the original sequence
    Country = factor(Country, levels = c("USA", "CHINA", "CANADA", "UNITED KINGDOM", "ITALY", 
                                         "GERMANY", "JAPAN", "AUSTRALIA", "FRANCE", "SWITZERLAND"))
  )

# Define colors
colors <- c("SCP_percent" = "#1f77b4",  # Blue
            "MCP_percent" = "#ff7f0e")  # Orange

# Create the plot
p <- ggplot(plot_data, aes(x = Country, y = Percentage, fill = Type)) +
  geom_bar(stat = "identity", 
           position = position_dodge(width = 0.8),
           width = 0.7) +
  coord_flip() +
  
  # Use the defined colors
  scale_fill_manual(
    name = "",
    values = colors,
    labels = c("SCP (%)", "MCP (%)")
  ) +
  
  # Set y-axis from 0 to 100
  scale_y_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, 20),
    expand = expansion(mult = c(0, 0.02))
  ) +
  
  # Remove the title (topic)
  labs(
    x = "",
    y = "Percentage (%)",
    caption = "SCP: Single Country Publications | MCP: Multiple Country Publications"
  ) +
  
  # Customize theme
  theme_minimal(base_size = 12) +
  theme(
    # Remove vertical grid lines
    panel.grid.major.y = element_blank(),
    panel.grid.minor.y = element_blank(),
    
    # Keep horizontal grid lines
    panel.grid.major.x = element_line(color = "grey90"),
    panel.grid.minor.x = element_blank(),
    
    # Style for axis
    axis.line.x = element_line(color = "black", size = 0.5),
    axis.ticks.x = element_line(color = "black", size = 0.5),
    
    # Legend at the top
    legend.position = "top",
    legend.justification = "left",
    legend.margin = margin(b = 5),
    
    # Title styling (Arial, size 18 bold)
    plot.title = element_text(family = "Arial", hjust = 0.5, 
                              face = "bold", size = 18,
                              margin = margin(b = 10)),
    
    # Country labels (Arial, size 12 bold)
    axis.text.y = element_text(family = "Arial", face = "bold", 
                               size = 12,
                               color = "black",
                               margin = margin(r = 10)),
    
    # Percentage labels (Arial, size 12 bold)
    axis.text.x = element_text(family = "Arial", face = "bold", color = "black", size = 12),
    
    # Y-axis title (Arial, size 12 bold)
    axis.title.x = element_text(family = "Arial", margin = margin(t = 10, b = 5)),
    
    # Caption (Arial, size 9)
    plot.caption = element_text(family = "Arial", hjust = 0, 
                                size = 9, 
                                color = "gray50", 
                                margin = margin(t = 10)),
    
    # Plot margins
    plot.margin = margin(20, 20, 20, 20)
  ) +
  
  # Ensure legend order
  guides(fill = guide_legend(reverse = FALSE))

# Display the plot
print(p)

# Save the plot
ggsave("SCP_MCP_distribution.png", p, width = 10, height = 7, dpi = 300, bg = "white")

# Create a summary table
cat("\n=============================================\n")
cat("SUMMARY TABLE: SCP AND MCP PERCENTAGES\n")
cat("=============================================\n\n")

summary_df <- data.frame(
  Country = data$Country,
  SCP_Count = data$SCP,
  SCP_Percent = round(data$SCP_percent, 1),
  MCP_Percent = data$MCP_percent,
  Total_Percent = round(data$SCP_percent + data$MCP_percent, 1)
)

print(summary_df)

# Alternative: Create a stacked bar chart
p_stacked <- ggplot(plot_data, aes(x = Country, y = Percentage, fill = Type)) +
  geom_bar(stat = "identity", width = 0.7) +
  coord_flip() +
  scale_fill_manual(values = colors, labels = c("SCP (%)", "MCP (%)")) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 20)) +
  labs(
    x = "",
    y = "Percentage (%)",
    fill = ""
  ) +
  theme_minimal() +
  theme(
    legend.position = "top",
    panel.grid.major.y = element_blank(),
    axis.text.y = element_text(family = "Arial", face = "bold", size = 12)
  )

print(p_stacked)
