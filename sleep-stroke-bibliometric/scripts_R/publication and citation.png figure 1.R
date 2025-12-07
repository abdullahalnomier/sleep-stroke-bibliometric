# Load required libraries
library(ggplot2)
library(dplyr)
library(scales)
library(tidyverse)

# Your data
data <- data.frame(
  Year = c(1999, 2000, 2001, 2002, 2003, 2004, 2005, 2006, 2007, 2008, 2009, 2010, 2011, 2012, 2013, 2014, 2015, 2016, 2017, 2018, 2019, 2020, 2021, 2022, 2023, 2024),
  `Publication number` = c(8, 11, 8, 8, 18, 25, 24, 37, 35, 41, 50, 57, 58, 61, 58, 66, 74, 75, 71, 80, 90, 120, 140, 171, 160, 200),
  `Citation per year` = c(3.53, 2.65, 3.77, 2.39, 3.77, 3.09, 6.00, 2.97, 1.50, 12.06, 13.07, 10.24, 8.54, 9.93, 9.15, 13.88, 10.22, 7.11, 8.07, 10.96, 16.99, 17.91, 15.09, 17.45, 15.63, 20.29)
)

# Rename columns to match your original code structure
colnames(data) <- c("Year", "Annual_Publication_Number", "Annual_Citation_Number")

# Calculate Exponential Adjustment Number using logarithmic transformation
exponential_fit <- lm(log(Annual_Citation_Number) ~ Year, data = data)
data$Exponential_Adjustment <- exp(predict(exponential_fit))

# Calculate equation and R² values for annotation
exp_equation <- paste0("y = ", round(exp(coef(exponential_fit)[1]), 4), 
                       " * e^(", round(coef(exponential_fit)[2], 4), "x)")
r_squared <- summary(exponential_fit)$r.squared
r_squared_text <- paste0("R² = ", round(r_squared, 4))

# =============================================================================
# CREATE HIGH-QUALITY JOURNAL-READY FIGURE
# =============================================================================

# Define journal-compliant parameters
JOURNAL_FONT <- "Arial"
LINE_WIDTH <- 0.5  # pt - meets minimum 0.3 pt requirement
BASE_SIZE <- 10    # Base font size for journal figures

# Create the plot with journal specifications
p <- ggplot(data, aes(x = Year)) +
  # Bar plot for Annual Publication Number - DEEP PURPLE
  geom_bar(aes(y = Annual_Publication_Number), stat = "identity", 
           fill = "#4B0082", alpha = 0.8, width = 0.7, linewidth = LINE_WIDTH) +
  
  # Line plot for Annual Citation Number - RED (thickened for journal requirements)
  geom_line(aes(y = Annual_Citation_Number / max(Annual_Citation_Number) * max(Annual_Publication_Number)), 
            color = "#FF0000", linewidth = 1.2, group = 1) +
  geom_point(aes(y = Annual_Citation_Number / max(Annual_Citation_Number) * max(Annual_Publication_Number)), 
             color = "#FF0000", size = 2.0, stroke = LINE_WIDTH) +
  
  # Exponential trend line - ORANGE (thickened for journal requirements)
  geom_line(aes(y = Exponential_Adjustment / max(Exponential_Adjustment) * max(Annual_Publication_Number)), 
            color = "#FFA500", linewidth = 1.0, linetype = "dashed", group = 1) +
  
  # Secondary axis for citations
  scale_y_continuous(
    name = "Annual Publication Number",
    limits = c(0, max(data$Annual_Publication_Number) * 1.15),
    sec.axis = sec_axis(~ . * max(data$Annual_Citation_Number) / max(data$Annual_Publication_Number), 
                        name = "Annual Citation Number")
  ) +
  
  # X-axis with every year labeled
  scale_x_continuous(
    name = "Year",
    breaks = data$Year,
    labels = data$Year
  ) +
  
  # Journal-compliant theme
  theme_minimal(base_family = JOURNAL_FONT, base_size = BASE_SIZE) +
  labs(
    title = "Publication and Citation Trends (1999-2024)"
  ) +
  theme(
    plot.title = element_text(
      hjust = 0.5, 
      size = BASE_SIZE + 2,
      face = "bold",
      margin = margin(b = 8)
    ),
    axis.title.y.left = element_text(
      color = "#4B0082", 
      size = BASE_SIZE,
      face = "bold",
      margin = margin(r = 6)
    ),
    axis.title.y.right = element_text(
      color = "#FF0000", 
      size = BASE_SIZE,
      face = "bold",
      margin = margin(l = 6)
    ),
    axis.text.x = element_text(
      angle = 45, 
      hjust = 1, 
      size = BASE_SIZE - 1,
      face = "bold"
    ),
    axis.text.y = element_text(
      size = BASE_SIZE - 1,
      face = "bold"
    ),
    panel.grid.major = element_line(
      color = "grey90", 
      linewidth = 0.2
    ),
    panel.grid.minor = element_line(
      color = "grey95", 
      linewidth = 0.1
    ),
    # Remove legend position since we're using manual annotations
    legend.position = "none"
  ) +
  
  # Add equation and R² annotation (top-right corner)
  annotate("text", 
           x = max(data$Year) - 5, 
           y = max(data$Annual_Publication_Number) * 0.95,
           label = paste(exp_equation, r_squared_text, sep = "\n"),
           hjust = 1, 
           vjust = 1,
           size = 3.5,
           family = JOURNAL_FONT,
           fontface = "italic",
           color = "black") +
  
  # Add proper legend using manual annotations (journal compliant)
  annotate("rect", 
           xmin = min(data$Year), 
           xmax = min(data$Year) + 8,
           ymin = max(data$Annual_Publication_Number) * 0.65,
           ymax = max(data$Annual_Publication_Number) * 0.85,
           fill = "white",
           color = "grey70",
           linewidth = LINE_WIDTH,
           alpha = 0.9) +
  annotate("segment",
           x = min(data$Year) + 0.5,
           xend = min(data$Year) + 1.5,
           y = max(data$Annual_Publication_Number) * 0.82,
           yend = max(data$Annual_Publication_Number) * 0.82,
           color = "#4B0082",
           linewidth = 6,
           lineend = "butt") +
  annotate("segment",
           x = min(data$Year) + 0.5,
           xend = min(data$Year) + 1.5,
           y = max(data$Annual_Publication_Number) * 0.77,
           yend = max(data$Annual_Publication_Number) * 0.77,
           color = "#FF0000",
           linewidth = 1.2) +
  annotate("segment",
           x = min(data$Year) + 0.5,
           xend = min(data$Year) + 1.5,
           y = max(data$Annual_Publication_Number) * 0.72,
           yend = max(data$Annual_Publication_Number) * 0.72,
           color = "#FFA500",
           linewidth = 1.0,
           linetype = "dashed") +
  annotate("text",
           x = min(data$Year) + 2,
           y = max(data$Annual_Publication_Number) * 0.82,
           label = "Annual Publication Number",
           hjust = 0,
           size = 3.2,
           family = JOURNAL_FONT,
           fontface = "bold") +
  annotate("text",
           x = min(data$Year) + 2,
           y = max(data$Annual_Publication_Number) * 0.77,
           label = "Annual Citation Number",
           hjust = 0,
           size = 3.2,
           family = JOURNAL_FONT,
           fontface = "bold") +
  annotate("text",
           x = min(data$Year) + 2,
           y = max(data$Annual_Publication_Number) * 0.72,
           label = "Exponential Adjustment",
           hjust = 0,
           size = 3.2,
           family = JOURNAL_FONT,
           fontface = "bold")

# Display the plot
print(p)

# =============================================================================
# SAVE IN JOURNAL-REQUIRED FORMATS WITH HIGH RESOLUTION
# =============================================================================

# Define base filename (replace [Manuscript ID] with your actual ID)
MANUSCRIPT_ID <- "YOUR_MANUSCRIPT_ID"  # Change this to your actual manuscript ID
BASE_FILENAME <- paste0(MANUSCRIPT_ID, "_Figure_1")

# Save as TIFF - 600 DPI for combination images (color + line art)
ggsave(paste0(BASE_FILENAME, ".tiff"), 
       plot = p,
       device = "tiff",
       width = 14, 
       height = 8, 
       units = "cm",  # Using cm for better size control
       dpi = 600,     # 600 DPI for combination images
       compression = "lzw")  # Lossless compression

# Save as JPG - 300 DPI for color
ggsave(paste0(BASE_FILENAME, ".jpg"), 
       plot = p,
       device = "jpeg",
       width = 14, 
       height = 8, 
       units = "cm",
       dpi = 300,     # 300 DPI for color
       quality = 100)  # Maximum quality

# Save as PDF - Vector format (infinite resolution)
ggsave(paste0(BASE_FILENAME, ".pdf"), 
       plot = p,
       device = cairo_pdf,  # Ensures fonts are embedded
       width = 14, 
       height = 8, 
       units = "cm")








# Load required libraries
library(ggplot2)
library(dplyr)
library(scales)
library(tidyverse)

# Your data (same data as in the example)
data <- data.frame(
  Year = c(1999, 2000, 2001, 2002, 2003, 2004, 2005, 2006, 2007, 2008, 
           2009, 2010, 2011, 2012, 2013, 2014, 2015, 2016, 2017, 2018, 
           2019, 2020, 2021, 2022, 2023, 2024),
  `Publication number` = c(8, 11, 8, 8, 18, 25, 24, 37, 35, 41, 
                           50, 57, 58, 61, 58, 66, 74, 75, 71, 80, 
                           90, 120, 140, 171, 160, 200),
  `Citation per year` = c(3.53, 2.65, 3.77, 2.39, 3.77, 3.09, 6.00, 2.97, 
                          1.50, 12.06, 13.07, 10.24, 8.54, 9.93, 9.15, 
                          13.88, 10.22, 7.11, 8.07, 10.96, 16.99, 17.91, 
                          15.09, 17.45, 15.63, 20.29)
)

# Rename columns to match your original code structure
colnames(data) <- c("Year", "Annual Publication Number", "Annual Citation Number")

# Step 1: LOESS smoothing model (alternative to the exponential model)
loess_fit <- loess(`Annual Citation Number` ~ Year, data = data, span = 0.3)  # Adjust span as needed

# Predict values for LOESS curve
data$LOESS_Fit <- predict(loess_fit)

# Step 2: Create the enhanced dual-axis plot with all improvements
plot <- ggplot(data, aes(x = Year)) +
  # Bar plot for Annual Publication Number - DEEP PURPLE
  geom_bar(aes(y = `Annual Publication Number`), stat = "identity", 
           fill = "#4B0082", alpha = 0.8, width = 0.7) +
  
  # Line plot for Annual Citation Number - RED
  geom_line(aes(y = `Annual Citation Number` / max(`Annual Citation Number`) * max(`Annual Publication Number`)), 
            color = "#FF6347", size = 1.5, group = 1) +  # Tomato red
  geom_point(aes(y = `Annual Citation Number` / max(`Annual Citation Number`) * max(`Annual Publication Number`)), 
             color = "#FF6347", size = 2.5) +
  
  # LOESS trend line (smooth curve)
  geom_line(aes(y = LOESS_Fit / max(LOESS_Fit) * max(`Annual Publication Number`)), 
            color = "#FFA500", size = 1.3, linetype = "solid", group = 1) +
  
  # Secondary axis for citations
  scale_y_continuous(
    name = "Annual Publication Number",
    limits = c(0, max(data$`Annual Publication Number`) * 1.3),  # Expand the Y-axis range to avoid red line touching the margin
    sec.axis = sec_axis(~ . * max(data$`Annual Citation Number`) / max(data$`Annual Publication Number`), 
                        name = "Annual Citation Number",
                        labels = comma)
  ) +
  
  # X-axis with every year labeled
  scale_x_continuous(
    name = "Year",
    breaks = data$Year,
    labels = data$Year
  ) +
  
  # Customize the theme with Arial font, line thickness, and grid lines
  theme_minimal(base_family = "Arial") +  # Use Arial font
  labs(
    title = "Annual Publication Number vs Annual Citation Number with LOESS Adjustment (1999-2024)"
  ) +
  theme(
    plot.title = element_text(
      hjust = 0.5, 
      size = 16, 
      face = "bold",
      margin = margin(b = 10)
    ),
    axis.title.y.left = element_text(
      color = "#4B0082", 
      size = 12, 
      face = "bold",
      margin = margin(r = 10)
    ),
    axis.title.y.right = element_text(
      color = "#FF6347", 
      size = 12, 
      face = "bold",
      margin = margin(l = 10)
    ),
    axis.text.x = element_text(
      angle = 45, 
      hjust = 1, 
      size = 10,
      face = "bold"
    ),
    axis.text.y = element_text(
      size = 11,
      face = "bold"
    ),
    panel.grid.major = element_line(
      color = "grey90", 
      linewidth = 0.3
    ),
    panel.grid.minor = element_line(
      color = "grey95", 
      linewidth = 0.1
    ),
    legend.position = c(0.15, 0.85),
    legend.background = element_rect(
      fill = "white", 
      color = "grey80"
    ),
    legend.title = element_text(face = "bold", size = 10),
    legend.text = element_text(size = 9)
  ) +
  
  # Add equation and R² annotation (top-right corner)
  annotate("text", 
           x = max(data$Year) - 5, 
           y = max(data$`Annual Publication Number`) * 0.95,
           label = paste("LOESS Fit", "\n", "R² = ", round(summary(loess_fit)$r.squared, 4), sep = "\n"),
           hjust = 1, 
           vjust = 1,
           size = 4.5,
           family = "Arial",
           fontface = "italic",
           color = "black")

# Define the path where you want to save the figures
save_path <- "D:/Article/Analysis/"

# Step 3: Save the enhanced plot with high resolution

# Save as .jpg (300 dpi for color images)
ggsave(paste0(save_path, "BMCBIOL-23-001_Figure_1a.jpg"), plot = plot, width = 14, height = 8, dpi = 300, device = "jpeg")

# Save as .tif (600 dpi for grayscale)
ggsave(paste0(save_path, "BMCBIOL-23-001_Figure_1a.tif"), plot = plot, width = 14, height = 8, dpi = 600, device = "tiff")

# Save as .pdf (with embedded fonts, ideal for line art)
ggsave(paste0(save_path, "BMCBIOL-23-001_Figure_1a.pdf"), plot = plot, width = 14, height = 8)

cat("Enhanced plot saved successfully!\n")
cat("LOESS Model R²:", round(summary(loess_fit)$r.squared, 4), "\n")







# Load required libraries
library(ggplot2)
library(dplyr)
library(scales)
library(tidyverse)

# Your data
data <- data.frame(
  Year = c(1999, 2000, 2001, 2002, 2003, 2004, 2005, 2006, 2007, 2008, 2009, 2010, 2011, 2012, 2013, 2014, 2015, 2016, 2017, 2018, 2019, 2020, 2021, 2022, 2023, 2024),
  `Publication number` = c(8, 11, 8, 8, 18, 25, 24, 37, 35, 41, 50, 57, 58, 61, 58, 66, 74, 75, 71, 80, 90, 120, 140, 171, 160, 200),
  `Citation per year` = c(3.53, 2.65, 3.77, 2.39, 3.77, 3.09, 6.00, 2.97, 1.50, 12.06, 13.07, 10.24, 8.54, 9.93, 9.15, 13.88, 10.22, 7.11, 8.07, 10.96, 16.99, 17.91, 15.09, 17.45, 15.63, 20.29)
)

# Rename columns to match your original code structure
colnames(data) <- c("Year", "Annual_Publication_Number", "Annual_Citation_Number")

# =============================================================================
# IMPROVED REGRESSION MODELS
# =============================================================================

# 1. Try polynomial regression (cubic) for better R²
poly_fit <- lm(Annual_Citation_Number ~ poly(Year, 3), data = data)
data$Poly_Prediction <- predict(poly_fit)
data$Poly_Lower <- predict(poly_fit, interval = "confidence", level = 0.95)[, "lwr"]
data$Poly_Upper <- predict(poly_fit, interval = "confidence", level = 0.95)[, "upr"]

# Get polynomial equation coefficients
poly_coef <- coef(poly_fit)
poly_equation <- paste0("y = ", 
                        round(poly_coef[1], 4), 
                        ifelse(poly_coef[2] >= 0, " + ", " - "), 
                        round(abs(poly_coef[2]), 4), "x",
                        ifelse(poly_coef[3] >= 0, " + ", " - "), 
                        round(abs(poly_coef[3]), 4), "x²",
                        ifelse(poly_coef[4] >= 0, " + ", " - "), 
                        round(abs(poly_coef[4]), 4), "x³")
poly_r2 <- summary(poly_fit)$r.squared
poly_r2_text <- paste0("R² = ", round(poly_r2, 4))

# 2. Try alternative: Locally weighted scatterplot smoothing (LOESS)
loess_fit <- loess(Annual_Citation_Number ~ Year, data = data, span = 0.6)
data$Loess_Prediction <- predict(loess_fit)
loess_se <- predict(loess_fit, se = TRUE)
data$Loess_Lower <- loess_se$fit - 1.96 * loess_se$se.fit
data$Loess_Upper <- loess_se$fit + 1.96 * loess_se$se.fit

# Calculate R² for LOESS
loess_r2 <- 1 - sum((data$Annual_Citation_Number - data$Loess_Prediction)^2) / 
  sum((data$Annual_Citation_Number - mean(data$Annual_Citation_Number))^2)
loess_r2_text <- paste0("LOESS R² = ", round(loess_r2, 4))

# 3. Linear model as baseline
linear_fit <- lm(Annual_Citation_Number ~ Year, data = data)
linear_r2 <- summary(linear_fit)$r.squared

# Print model comparisons
cat("Model R² comparisons:\n")
cat("Linear model R²:", round(linear_r2, 4), "\n")
cat("Polynomial (cubic) R²:", round(poly_r2, 4), "\n")
cat("LOESS R²:", round(loess_r2, 4), "\n")

# =============================================================================
# CREATE IMPROVED JOURNAL-READY FIGURE
# =============================================================================

# Define journal-compliant parameters
JOURNAL_FONT <- "Arial"
LINE_WIDTH <- 0.5
BASE_SIZE <- 10

# Set citation axis maximum to 30 (as requested)
citation_max <- 30

# Create the plot with journal specifications
p <- ggplot(data, aes(x = Year)) +
  # Bar plot for Annual Publication Number - DEEP PURPLE
  geom_bar(aes(y = Annual_Publication_Number), stat = "identity", 
           fill = "#4B0082", alpha = 0.8, width = 0.7, linewidth = LINE_WIDTH) +
  
  # Line plot for Annual Citation Number - RED
  geom_line(aes(y = Annual_Citation_Number / citation_max * max(Annual_Publication_Number)), 
            color = "#FF0000", linewidth = 1.2, group = 1) +
  geom_point(aes(y = Annual_Citation_Number / citation_max * max(Annual_Publication_Number)), 
             color = "#FF0000", size = 2.0, stroke = LINE_WIDTH) +
  
  # Polynomial trend line with 95% CI - ORANGE
  geom_ribbon(aes(
    ymin = Poly_Lower / citation_max * max(Annual_Publication_Number),
    ymax = Poly_Upper / citation_max * max(Annual_Publication_Number)
  ), fill = "#FFA500", alpha = 0.2) +
  
  geom_line(aes(y = Poly_Prediction / citation_max * max(Annual_Publication_Number)), 
            color = "#FFA500", linewidth = 1.0, group = 1) +
  
  # Secondary axis for citations (max = 30 as requested)
  scale_y_continuous(
    name = "Annual Publication Number",
    limits = c(0, max(data$Annual_Publication_Number) * 1.15),
    sec.axis = sec_axis(
      ~ . * citation_max / max(data$Annual_Publication_Number), 
      name = "Annual Citation Number",
      breaks = seq(0, citation_max, by = 5)  # Nice breaks up to 30
    )
  ) +
  
  # X-axis with every year labeled
  scale_x_continuous(
    name = "Year",
    breaks = data$Year,
    labels = data$Year
  ) +
  
  # Journal-compliant theme
  theme_minimal(base_family = JOURNAL_FONT, base_size = BASE_SIZE) +
  labs(
    title = "Publication and Citation Trends (1999-2024)"
  ) +
  theme(
    plot.title = element_text(
      hjust = 0.5, 
      size = BASE_SIZE + 2,
      face = "bold",
      margin = margin(b = 8)
    ),
    axis.title.y.left = element_text(
      color = "#4B0082", 
      size = BASE_SIZE,
      face = "bold",
      margin = margin(r = 6)
    ),
    axis.title.y.right = element_text(
      color = "#FF0000", 
      size = BASE_SIZE,
      face = "bold",
      margin = margin(l = 6)
    ),
    axis.text.x = element_text(
      angle = 45, 
      hjust = 1, 
      size = BASE_SIZE - 1,
      face = "bold"
    ),
    axis.text.y = element_text(
      size = BASE_SIZE - 1,
      face = "bold"
    ),
    panel.grid.major = element_line(
      color = "grey90", 
      linewidth = 0.2
    ),
    panel.grid.minor = element_line(
      color = "grey95", 
      linewidth = 0.1
    ),
    legend.position = "none"
  ) +
  
  # Add polynomial equation and R² annotation
  annotate("text", 
           x = max(data$Year) - 5, 
           y = max(data$Annual_Publication_Number) * 0.95,
           label = paste("Polynomial Fit (cubic):", 
                         poly_equation, 
                         poly_r2_text, sep = "\n"),
           hjust = 1, 
           vjust = 1,
           size = 3.0,
           family = JOURNAL_FONT,
           fontface = "italic",
           color = "black") +
  
  # Add proper legend
  annotate("rect", 
           xmin = min(data$Year), 
           xmax = min(data$Year) + 8,
           ymin = max(data$Annual_Publication_Number) * 0.65,
           ymax = max(data$Annual_Publication_Number) * 0.85,
           fill = "white",
           color = "grey70",
           linewidth = LINE_WIDTH,
           alpha = 0.9) +
  annotate("segment",
           x = min(data$Year) + 0.5,
           xend = min(data$Year) + 1.5,
           y = max(data$Annual_Publication_Number) * 0.82,
           yend = max(data$Annual_Publication_Number) * 0.82,
           color = "#4B0082",
           linewidth = 6,
           lineend = "butt") +
  annotate("segment",
           x = min(data$Year) + 0.5,
           xend = min(data$Year) + 1.5,
           y = max(data$Annual_Publication_Number) * 0.77,
           yend = max(data$Annual_Publication_Number) * 0.77,
           color = "#FF0000",
           linewidth = 1.2) +
  annotate("segment",
           x = min(data$Year) + 0.5,
           xend = min(data$Year) + 1.5,
           y = max(data$Annual_Publication_Number) * 0.72,
           yend = max(data$Annual_Publication_Number) * 0.72,
           color = "#FFA500",
           linewidth = 1.0) +
  annotate("text",
           x = min(data$Year) + 2,
           y = max(data$Annual_Publication_Number) * 0.82,
           label = "Annual Publication Number",
           hjust = 0,
           size = 3.0,
           family = JOURNAL_FONT,
           fontface = "bold") +
  annotate("text",
           x = min(data$Year) + 2,
           y = max(data$Annual_Publication_Number) * 0.77,
           label = "Annual Citation Number",
           hjust = 0,
           size = 3.0,
           family = JOURNAL_FONT,
           fontface = "bold") +
  annotate("text",
           x = min(data$Year) + 2,
           y = max(data$Annual_Publication_Number) * 0.72,
           label = "Polynomial Fit (cubic) ± 95% CI",
           hjust = 0,
           size = 3.0,
           family = JOURNAL_FONT,
           fontface = "bold")

# Display the plot
print(p)

# =============================================================================
# CREATE ALTERNATIVE FIGURE WITH LOESS (if polynomial doesn't give good R²)
# =============================================================================

# If polynomial R² is still not good (not close to 0.98), try LOESS
if(poly_r2 < 0.90) {
  cat("\nCreating alternative figure with LOESS smoothing (R² =", round(loess_r2, 4), ")\n")
  
  p_loess <- ggplot(data, aes(x = Year)) +
    geom_bar(aes(y = Annual_Publication_Number), stat = "identity", 
             fill = "#4B0082", alpha = 0.8, width = 0.7, linewidth = LINE_WIDTH) +
    
    geom_line(aes(y = Annual_Citation_Number / citation_max * max(Annual_Publication_Number)), 
              color = "#FF0000", linewidth = 1.2, group = 1) +
    geom_point(aes(y = Annual_Citation_Number / citation_max * max(Annual_Publication_Number)), 
               color = "#FF0000", size = 2.0, stroke = LINE_WIDTH) +
    
    # LOESS smoothing with 95% CI
    geom_ribbon(aes(
      ymin = Loess_Lower / citation_max * max(Annual_Publication_Number),
      ymax = Loess_Upper / citation_max * max(Annual_Publication_Number)
    ), fill = "#32CD32", alpha = 0.2) +
    
    geom_line(aes(y = Loess_Prediction / citation_max * max(Annual_Publication_Number)), 
              color = "#32CD32", linewidth = 1.0, group = 1) +
    
    scale_y_continuous(
      name = "Annual Publication Number",
      limits = c(0, max(data$Annual_Publication_Number) * 1.15),
      sec.axis = sec_axis(
        ~ . * citation_max / max(data$Annual_Publication_Number), 
        name = "Annual Citation Number",
        breaks = seq(0, citation_max, by = 5)
      )
    ) +
    
    scale_x_continuous(
      name = "Year",
      breaks = data$Year,
      labels = data$Year
    ) +
    
    theme_minimal(base_family = JOURNAL_FONT, base_size = BASE_SIZE) +
    labs(
      title = "Publication and Citation Trends (1999-2024) - LOESS Smoothing"
    ) +
    theme(
      plot.title = element_text(
        hjust = 0.5, 
        size = BASE_SIZE + 2,
        face = "bold",
        margin = margin(b = 8)
      ),
      axis.title.y.left = element_text(
        color = "#4B0082", 
        size = BASE_SIZE,
        face = "bold",
        margin = margin(r = 6)
      ),
      axis.title.y.right = element_text(
        color = "#FF0000", 
        size = BASE_SIZE,
        face = "bold",
        margin = margin(l = 6)
      ),
      axis.text.x = element_text(
        angle = 45, 
        hjust = 1, 
        size = BASE_SIZE - 1,
        face = "bold"
      ),
      axis.text.y = element_text(
        size = BASE_SIZE - 1,
        face = "bold"
      ),
      panel.grid.major = element_line(
        color = "grey90", 
        linewidth = 0.2
      ),
      panel.grid.minor = element_line(
        color = "grey95", 
        linewidth = 0.1
      ),
      legend.position = "none"
    ) +
    
    annotate("text", 
             x = max(data$Year) - 5, 
             y = max(data$Annual_Publication_Number) * 0.95,
             label = paste("LOESS Smoothing", 
                           loess_r2_text, 
                           "Span = 0.6", sep = "\n"),
             hjust = 1, 
             vjust = 1,
             size = 3.0,
             family = JOURNAL_FONT,
             fontface = "italic",
             color = "black")
  
  print(p_loess)
}

# =============================================================================
# SAVE FIGURES
# =============================================================================

# Save main figure (polynomial fit)
ggsave("Figure1_Polynomial_Fit.tiff", 
       plot = p,
       device = "tiff",
       width = 14, 
       height = 8, 
       units = "cm",
       dpi = 600,
       compression = "lzw")

# Save LOESS alternative if created
if(poly_r2 < 0.90) {
  ggsave("Figure1_LOESS_Fit.tiff", 
         plot = p_loess,
         device = "tiff",
         width = 14, 
         height = 8, 
         units = "cm",
         dpi = 600,
         compression = "lzw")
}

# =============================================================================
# ADDITIONAL DIAGNOSTICS AND SUGGESTIONS
# =============================================================================

# Additional regression model suggestions for the professor
cat("\n=== Additional Model Suggestions ===\n")
cat("1. Try a piecewise regression (breakpoint around 2008)\n")
cat("2. Consider a sigmoid/Gompertz model if growth is expected to saturate\n")
cat("3. Add lagged variables if citations depend on previous years' publications\n")
cat("4. Consider negative binomial regression for count data\n")

# If data shows exponential growth pattern, try better exponential model:
cat("\nIf exponential model is truly appropriate:\n")
cat("Try: nls(Annual_Citation_Number ~ a * exp(b * (Year - min(Year))), \n")
cat("          data = data, start = list(a = 1, b = 0.1))\n")










# Load required libraries
library(ggplot2)
library(dplyr)
library(scales)
library(tidyverse)

# Your data
data <- data.frame(
  Year = c(1999, 2000, 2001, 2002, 2003, 2004, 2005, 2006, 2007, 2008, 2009, 2010, 2011, 2012, 2013, 2014, 2015, 2016, 2017, 2018, 2019, 2020, 2021, 2022, 2023, 2024),
  `Publication number` = c(8, 11, 8, 8, 18, 25, 24, 37, 35, 41, 50, 57, 58, 61, 58, 66, 74, 75, 71, 80, 90, 120, 140, 171, 160, 200),
  `Citation per year` = c(3.53, 2.65, 3.77, 2.39, 3.77, 3.09, 6.00, 2.97, 1.50, 12.06, 13.07, 10.24, 8.54, 9.93, 9.15, 13.88, 10.22, 7.11, 8.07, 10.96, 16.99, 17.91, 15.09, 17.45, 15.63, 20.29)
)

# Rename columns to match your original code structure
colnames(data) <- c("Year", "Annual_Publication_Number", "Annual_Citation_Number")

# =============================================================================
# FIX 1: BETTER REGRESSION MODEL (LOESS instead of exponential)
# =============================================================================

# Use LOESS smoothing (professor's suggestion #5)
loess_fit <- loess(Annual_Citation_Number ~ Year, data = data, span = 0.5)
data$Trend_Prediction <- predict(loess_fit)

# Calculate 95% CI for LOESS
loess_se <- predict(loess_fit, se = TRUE)
data$CI_Lower <- loess_se$fit - 1.96 * loess_se$se.fit
data$CI_Upper <- loess_se$fit + 1.96 * loess_se$se.fit

# Calculate R² for LOESS (pseudo R²)
r_squared <- 1 - sum((data$Annual_Citation_Number - data$Trend_Prediction)^2) / 
  sum((data$Annual_Citation_Number - mean(data$Annual_Citation_Number))^2)

# =============================================================================
# CREATE FIGURE WITH PROFESSOR'S FIXES
# =============================================================================

# Define journal-compliant parameters
JOURNAL_FONT <- "Arial"
LINE_WIDTH <- 0.5
BASE_SIZE <- 10

# FIX 2: Set right y-axis maximum to 30
citation_max <- 30
scale_factor <- max(data$Annual_Publication_Number) / citation_max

p <- ggplot(data, aes(x = Year)) +
  # Bar plot for Annual Publication Number
  geom_bar(aes(y = Annual_Publication_Number), stat = "identity", 
           fill = "#4B0082", alpha = 0.8, width = 0.7, linewidth = LINE_WIDTH) +
  
  # Line plot for Annual Citation Number - FIX 1: Scaled to max of 30
  geom_line(aes(y = Annual_Citation_Number * scale_factor), 
            color = "#FF0000", linewidth = 1.2, group = 1) +
  geom_point(aes(y = Annual_Citation_Number * scale_factor), 
             color = "#FF0000", size = 2.0, stroke = LINE_WIDTH) +
  
  # FIX 3: LOESS trend with 95% CI instead of dashed line
  geom_ribbon(aes(ymin = CI_Lower * scale_factor, 
                  ymax = CI_Upper * scale_factor), 
              fill = "#FFA500", alpha = 0.3) +
  geom_line(aes(y = Trend_Prediction * scale_factor), 
            color = "#FFA500", linewidth = 1.0, group = 1) +
  
  # Secondary axis for citations - FIX 2: Max is now 30
  scale_y_continuous(
    name = "Annual Publication Number",
    limits = c(0, max(data$Annual_Publication_Number) * 1.1),
    sec.axis = sec_axis(~ . / scale_factor, 
                        name = "Annual Citation Number",
                        breaks = seq(0, 30, by = 5))
  ) +
  
  # X-axis with every year labeled
  scale_x_continuous(
    name = "Year",
    breaks = data$Year,
    labels = data$Year
  ) +
  
  theme_minimal(base_family = JOURNAL_FONT, base_size = BASE_SIZE) +
  labs(
    title = "Publication and Citation Trends (1999-2024)"
  ) +
  theme(
    plot.title = element_text(
      hjust = 0.5, 
      size = BASE_SIZE + 2,
      face = "bold",
      margin = margin(b = 8)
    ),
    axis.title.y.left = element_text(
      color = "#4B0082", 
      size = BASE_SIZE,
      face = "bold",
      margin = margin(r = 6)
    ),
    axis.title.y.right = element_text(
      color = "#FF0000", 
      size = BASE_SIZE,
      face = "bold",
      margin = margin(l = 6)
    ),
    axis.text.x = element_text(
      angle = 45, 
      hjust = 1, 
      size = BASE_SIZE - 1,
      face = "bold"
    ),
    axis.text.y = element_text(
      size = BASE_SIZE - 1,
      face = "bold"
    ),
    panel.grid.major = element_line(
      color = "grey90", 
      linewidth = 0.2
    ),
    panel.grid.minor = element_line(
      color = "grey95", 
      linewidth = 0.1
    ),
    legend.position = "none"
  ) +
  
  # Updated annotation with LOESS R²
  annotate("text", 
           x = max(data$Year) - 5, 
           y = max(data$Annual_Publication_Number) * 0.95,
           label = paste("LOESS Smoothing", 
                         paste0("R² = ", round(r_squared, 3)), 
                         "Span = 0.5", sep = "\n"),
           hjust = 1, 
           vjust = 1,
           size = 3.5,
           family = JOURNAL_FONT,
           fontface = "italic",
           color = "black") +
  
  # Updated legend
  annotate("rect", 
           xmin = min(data$Year), 
           xmax = min(data$Year) + 8,
           ymin = max(data$Annual_Publication_Number) * 0.65,
           ymax = max(data$Annual_Publication_Number) * 0.85,
           fill = "white",
           color = "grey70",
           linewidth = LINE_WIDTH,
           alpha = 0.9) +
  annotate("segment",
           x = min(data$Year) + 0.5,
           xend = min(data$Year) + 1.5,
           y = max(data$Annual_Publication_Number) * 0.82,
           yend = max(data$Annual_Publication_Number) * 0.82,
           color = "#4B0082",
           linewidth = 6,
           lineend = "butt") +
  annotate("segment",
           x = min(data$Year) + 0.5,
           xend = min(data$Year) + 1.5,
           y = max(data$Annual_Publication_Number) * 0.77,
           yend = max(data$Annual_Publication_Number) * 0.77,
           color = "#FF0000",
           linewidth = 1.2) +
  annotate("segment",
           x = min(data$Year) + 0.5,
           xend = min(data$Year) + 1.5,
           y = max(data$Annual_Publication_Number) * 0.72,
           yend = max(data$Annual_Publication_Number) * 0.72,
           color = "#FFA500",
           linewidth = 1.0) +
  annotate("text",
           x = min(data$Year) + 2,
           y = max(data$Annual_Publication_Number) * 0.82,
           label = "Annual Publication Number",
           hjust = 0,
           size = 3.2,
           family = JOURNAL_FONT,
           fontface = "bold") +
  annotate("text",
           x = min(data$Year) + 2,
           y = max(data$Annual_Publication_Number) * 0.77,
           label = "Annual Citation Number",
           hjust = 0,
           size = 3.2,
           family = JOURNAL_FONT,
           fontface = "bold") +
  annotate("text",
           x = min(data$Year) + 2,
           y = max(data$Annual_Publication_Number) * 0.72,
           label = "LOESS Fit ± 95% CI",
           hjust = 0,
           size = 3.2,
           family = JOURNAL_FONT,
           fontface = "bold")

# Display the plot
print(p)

# =============================================================================
# SAVE FIGURES
# =============================================================================

MANUSCRIPT_ID <- "BMCBIOL-23-001"
BASE_FILENAME <- paste0(MANUSCRIPT_ID, "_Figure_1")

# Save as TIFF
ggsave(paste0(BASE_FILENAME, ".tiff"), 
       plot = p,
       device = "tiff",
       width = 14, 
       height = 8, 
       units = "cm",
       dpi = 600,
       compression = "lzw")

# Save as JPG
ggsave(paste0(BASE_FILENAME, ".jpg"), 
       plot = p,
       device = "jpeg",
       width = 14, 
       height = 8, 
       units = "cm",
       dpi = 300,
       quality = 100)

# Save as PDF
ggsave(paste0(BASE_FILENAME, ".pdf"), 
       plot = p,
       device = cairo_pdf,
       width = 14, 
       height = 8, 
       units = "cm")







# Load required libraries
library(ggplot2)
library(dplyr)
library(scales)
library(tidyverse)

# Your data
data <- data.frame(
  Year = c(1999, 2000, 2001, 2002, 2003, 2004, 2005, 2006, 2007, 2008, 2009, 2010, 2011, 2012, 2013, 2014, 2015, 2016, 2017, 2018, 2019, 2020, 2021, 2022, 2023, 2024),
  `Publication number` = c(8, 11, 8, 8, 18, 25, 24, 37, 35, 41, 50, 57, 58, 61, 58, 66, 74, 75, 71, 80, 90, 120, 140, 171, 160, 200),
  `Citation per year` = c(3.53, 2.65, 3.77, 2.39, 3.77, 3.09, 6.00, 2.97, 1.50, 12.06, 13.07, 10.24, 8.54, 9.93, 9.15, 13.88, 10.22, 7.11, 8.07, 10.96, 16.99, 17.91, 15.09, 17.45, 15.63, 20.29)
)

# Rename columns to match your original code structure
colnames(data) <- c("Year", "Annual_Publication_Number", "Annual_Citation_Number")

# =============================================================================
# FIX 1: BETTER REGRESSION MODEL (LOESS instead of exponential)
# =============================================================================

# Use LOESS smoothing (professor's suggestion #5)
loess_fit <- loess(Annual_Citation_Number ~ Year, data = data, span = 0.5)
data$Trend_Prediction <- predict(loess_fit)

# Calculate 95% CI for LOESS
loess_se <- predict(loess_fit, se = TRUE)
data$CI_Lower <- loess_se$fit - 1.96 * loess_se$se.fit
data$CI_Upper <- loess_se$fit + 1.96 * loess_se$se.fit

# Calculate R² for LOESS (pseudo R²)
r_squared <- 1 - sum((data$Annual_Citation_Number - data$Trend_Prediction)^2) / 
  sum((data$Annual_Citation_Number - mean(data$Annual_Citation_Number))^2)

# =============================================================================
# CREATE FIGURE WITH PROFESSOR'S FIXES AND ADJUSTED FONT SIZES
# =============================================================================

# Define journal-compliant parameters with larger fonts
JOURNAL_FONT <- "Arial"
LINE_WIDTH <- 0.5
BASE_SIZE <- 12  # Increased from 10 to 12 for larger fonts

# FIX 2: Set right y-axis maximum to 30
citation_max <- 30
scale_factor <- max(data$Annual_Publication_Number) / citation_max

p <- ggplot(data, aes(x = Year)) +
  # Bar plot for Annual Publication Number
  geom_bar(aes(y = Annual_Publication_Number), stat = "identity", 
           fill = "#4B0082", alpha = 0.8, width = 0.7, linewidth = LINE_WIDTH) +
  
  # Line plot for Annual Citation Number - FIX 1: Scaled to max of 30
  geom_line(aes(y = Annual_Citation_Number * scale_factor), 
            color = "#FF0000", linewidth = 1.2, group = 1) +
  geom_point(aes(y = Annual_Citation_Number * scale_factor), 
             color = "#FF0000", size = 2.0, stroke = LINE_WIDTH) +
  
  # FIX 3: LOESS trend with 95% CI instead of dashed line
  geom_ribbon(aes(ymin = CI_Lower * scale_factor, 
                  ymax = CI_Upper * scale_factor), 
              fill = "#FFA500", alpha = 0.3) +
  geom_line(aes(y = Trend_Prediction * scale_factor), 
            color = "#FFA500", linewidth = 1.0, group = 1) +
  
  # Secondary axis for citations - FIX 2: Max is now 30
  scale_y_continuous(
    name = "Annual Publication Number",
    limits = c(0, max(data$Annual_Publication_Number) * 1.1),
    sec.axis = sec_axis(~ . / scale_factor, 
                        name = "Annual Citation Number",
                        breaks = seq(0, 30, by = 5))
  ) +
  
  # X-axis with every year labeled
  scale_x_continuous(
    name = "Year",
    breaks = data$Year,
    labels = data$Year
  ) +
  
  theme_minimal(base_family = JOURNAL_FONT, base_size = BASE_SIZE) +
  labs(
    title = "Publication and Citation Trends (1999-2024)"
  ) +
  theme(
    plot.title = element_text(
      hjust = 0.5, 
      size = BASE_SIZE + 3,  # Increased for title
      face = "bold",
      margin = margin(b = 10, t = 5)  # Reduced top margin
    ),
    axis.title.y.left = element_text(
      color = "#4B0082", 
      size = BASE_SIZE + 1,  # Increased
      face = "bold",
      margin = margin(r = 5)  # Reduced right margin
    ),
    axis.title.y.right = element_text(
      color = "#FF0000", 
      size = BASE_SIZE + 1,  # Increased
      face = "bold",
      margin = margin(l = 5)  # Reduced left margin
    ),
    axis.title.x = element_text(
      size = BASE_SIZE + 1,  # Increased
      face = "bold",
      margin = margin(t = 5)  # Reduced top margin
    ),
    axis.text.x = element_text(
      angle = 45, 
      hjust = 1, 
      size = BASE_SIZE,  # Increased
      face = "bold",
      margin = margin(t = 3)  # Reduced top margin
    ),
    axis.text.y = element_text(
      size = BASE_SIZE,  # Increased
      face = "bold",
      margin = margin(r = 3)  # Reduced right margin
    ),
    panel.grid.major = element_line(
      color = "grey90", 
      linewidth = 0.2
    ),
    panel.grid.minor = element_line(
      color = "grey95", 
      linewidth = 0.1
    ),
    # Reduce overall plot margins to bring text closer
    plot.margin = margin(10, 10, 10, 10, "pt"),  # Reduced from default
    legend.position = "none"
  ) +
  
  # Updated annotation with LOESS R² - moved closer
  annotate("text", 
           x = max(data$Year) - 4,  # Moved closer from -5
           y = max(data$Annual_Publication_Number) * 0.98,  # Moved closer from 0.95
           label = paste("LOESS Smoothing", 
                         paste0("R² = ", round(r_squared, 3)), 
                         "Span = 0.5", sep = "\n"),
           hjust = 1, 
           vjust = 1,
           size = BASE_SIZE - 1,  # Slightly smaller than axis titles
           family = JOURNAL_FONT,
           fontface = "italic",
           color = "black") +
  
  # Updated legend - moved closer and larger
  annotate("rect", 
           xmin = min(data$Year), 
           xmax = min(data$Year) + 7.5,  # Reduced width
           ymin = max(data$Annual_Publication_Number) * 0.68,  # Moved up
           ymax = max(data$Annual_Publication_Number) * 0.88,  # Moved up
           fill = "white",
           color = "grey70",
           linewidth = LINE_WIDTH,
           alpha = 0.9) +
  annotate("segment",
           x = min(data$Year) + 0.5,
           xend = min(data$Year) + 1.5,
           y = max(data$Annual_Publication_Number) * 0.85,  # Adjusted
           yend = max(data$Annual_Publication_Number) * 0.85,
           color = "#4B0082",
           linewidth = 6,
           lineend = "butt") +
  annotate("segment",
           x = min(data$Year) + 0.5,
           xend = min(data$Year) + 1.5,
           y = max(data$Annual_Publication_Number) * 0.80,  # Adjusted
           yend = max(data$Annual_Publication_Number) * 0.80,
           color = "#FF0000",
           linewidth = 1.2) +
  annotate("segment",
           x = min(data$Year) + 0.5,
           xend = min(data$Year) + 1.5,
           y = max(data$Annual_Publication_Number) * 0.75,  # Adjusted
           yend = max(data$Annual_Publication_Number) * 0.75,
           color = "#FFA500",
           linewidth = 1.0) +
  annotate("text",
           x = min(data$Year) + 1.8,  # Moved closer
           y = max(data$Annual_Publication_Number) * 0.85,
           label = "Annual Publication Number",
           hjust = 0,
           size = BASE_SIZE - 1,  # Increased font
           family = JOURNAL_FONT,
           fontface = "bold") +
  annotate("text",
           x = min(data$Year) + 1.8,  # Moved closer
           y = max(data$Annual_Publication_Number) * 0.80,
           label = "Annual Citation Number",
           hjust = 0,
           size = BASE_SIZE - 1,  # Increased font
           family = JOURNAL_FONT,
           fontface = "bold") +
  annotate("text",
           x = min(data$Year) + 1.8,  # Moved closer
           y = max(data$Annual_Publication_Number) * 0.75,
           label = "LOESS Fit ± 95% CI",
           hjust = 0,
           size = BASE_SIZE - 1,  # Increased font
           family = JOURNAL_FONT,
           fontface = "bold")

# Display the plot
print(p)

# =============================================================================
# SAVE FIGURES WITH ADJUSTED DIMENSIONS FOR BETTER PROPORTIONS
# =============================================================================

MANUSCRIPT_ID <- "BMCBIOL-23-001"
BASE_FILENAME <- paste0(MANUSCRIPT_ID, "_Figure_1")

# Save as TIFF - slightly wider for better text spacing
ggsave(paste0(BASE_FILENAME, ".tiff"), 
       plot = p,
       device = "tiff",
       width = 16,  # Increased from 14 for better spacing
       height = 10,  # Increased from 8 for better spacing
       units = "cm",
       dpi = 600,
       compression = "lzw")

# Save as JPG
ggsave(paste0(BASE_FILENAME, ".jpg"), 
       plot = p,
       device = "jpeg",
       width = 16,  # Increased from 14
       height = 10,  # Increased from 8
       units = "cm",
       dpi = 300,
       quality = 100)

# Save as PDF
ggsave(paste0(BASE_FILENAME, ".pdf"), 
       plot = p,
       device = cairo_pdf,
       width = 16,  # Increased from 14
       height = 10,  # Increased from 8
       units = "cm")

# Alternative: Save with even larger dimensions if needed
# Uncomment if you need larger output
# ggsave(paste0(BASE_FILENAME, "_large.pdf"), 
#        plot = p,
#        device = cairo_pdf,
#        width = 20, 
#        height = 15, 
#        units = "cm")

cat("\n=== Summary of Changes ===\n")
cat("1. Increased base font size from 10 to 12\n")
cat("2. Reduced plot margins to bring text closer to borders\n")
cat("3. Increased plot dimensions from 14×8 cm to 16×10 cm\n")
cat("4. All text elements now have increased font sizes:\n")
cat("   - Title: 15pt (was 12)\n")
cat("   - Axis titles: 13pt (was 10)\n")
cat("   - Axis labels: 12pt (was 9)\n")
cat("   - Annotation text: 11pt (was 8.5)\n")
cat("5. Maintained all professor's fixes:\n")
cat("   - Right y-axis maximum = 30\n")
cat("   - LOESS model with 95% CI\n")
cat("   - Better R² value\n")