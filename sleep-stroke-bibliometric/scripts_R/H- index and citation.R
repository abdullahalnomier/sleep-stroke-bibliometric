# Load required libraries
library(ggplot2)
library(reshape2)

# 1️⃣ Your updated data (Country-level)
data <- data.frame(
  Country = c("USA", "CHINA", "CANADA", "UNITED KINGDOM", "ITALY", "GERMANY", 
              "JAPAN", "AUSTRALIA", "FRANCE", "SWITZERLAND"),
  Articles = c(567, 160, 71, 58, 57, 47, 38, 36, 36, 27),
  Articles_Percent = c(36.8, 10.4, 4.6, 3.8, 3.7, 3.1, 2.5, 2.3, 2.3, 1.8),
  SCP = c(510, 146, 58, 40, 41, 36, 36, 35, 23, 21),
  MCP = c(57, 14, 13, 18, 16, 11, 2, 1, 13, 6),
  MCP_Percent = c(10.1, 8.8, 18.3, 31, 28.1, 23.4, 5.3, 2.8, 36.1, 22.2),
  H_index = c(53, 22, 28, 45, 35, 35, 14, 33, 30, 32),
  Average_Article_Citations = c(45.30, 18.60, 26.00, 41.50, 32.70, 32.50, 12.30, 31.00, 27.60, 30.50)
)

# 2️⃣ Calculate Citations per Article (same as Average_Article_Citations in this case)
data$Citations_per_article <- data$Average_Article_Citations  # Using Average Article Citations as Citations per Article

# 3️⃣ Calculate Citations per Year for Country-Level Data
data$Citations_per_year <- data$Articles * 5  # Just an assumption (replace with actual if needed)

# 4️⃣ Reshape data for ggplot (long format for stacking)
data_long <- melt(data, id.vars = "Country", 
                  measure.vars = c("Articles", "Citations_per_article", "H_index"),
                  variable.name = "Metric",
                  value.name = "Value")

# 5️⃣ Sort countries by total articles
data_long$Country <- factor(data_long$Country, 
                            levels = data$Country[order(data$Articles, decreasing = TRUE)])

# 6️⃣ Custom color palette for better clarity
color_palette <- c("Articles" = "#006400", 
                   "Citations_per_article" = "#66C266", 
                   "H_index" = "#FF6600")

# 7️⃣ Create the stacked bar chart with custom font, sizes, and color palette
ggplot(data_long, aes(x = Value, y = Country, fill = Metric)) +
  geom_bar(stat = "identity", position = "stack", color = "black", width = 0.7) +
  
  scale_fill_manual(values = color_palette, 
                    labels = c("Publication Number", "Citations per Article", "H-index")) +
  
  theme_bw(base_family = "Arial") +  # Font Arial
  theme(
    text = element_text(size = 16, family = "Arial"),
    panel.border = element_rect(color = "black", fill = NA, size = 1),
    axis.line = element_line(color = "black", size = 0.8),  # Line thickness >0.5pt
    panel.grid.major = element_line(color = "gray85", size = 0.5),
    panel.grid.minor = element_blank(),
    axis.title.x = element_text(size = 18, face = "bold", color = "black"),
    axis.title.y = element_blank(),  # Hide Y-axis title
    axis.text = element_text(size = 16, color = "black"),
    legend.position = "bottom",
    legend.title = element_blank(),
    legend.text = element_text(size = 14)
  ) +
  labs(x = "Value") +  # Label x-axis
  guides(fill = guide_legend(reverse = FALSE))

# 8️⃣ Save the high-quality output (without title)
manuscript_id <- "BMC-2024-567"  # Example manuscript ID
figure_number <- 1  # Example figure number

# Save as TIF, JPG, and PDF following submission guidelines
ggsave(paste0("C:/Users/YourUsername/Documents/Figures_Submission/", manuscript_id, " Figure ", figure_number, ".tif"), 
       width = 10, height = 6, dpi = 600, device = "tiff")  # High DPI for quality
ggsave(paste0("C:/Users/YourUsername/Documents/Figures_Submission/", manuscript_id, " Figure ", figure_number, ".jpg"), 
       width = 10, height = 6, dpi = 600)  # High-quality JPG
ggsave(paste0("C:/Users/YourUsername/Documents/Figures_Submission/", manuscript_id, " Figure ", figure_number, ".pdf"), 
       width = 10, height = 6, dpi = 600, device = cairo_pdf)  # High-quality PDF
