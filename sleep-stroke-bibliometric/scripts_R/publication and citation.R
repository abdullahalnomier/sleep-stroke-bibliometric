# ============================================================
# 📊 Annual Publications & Citations per Year of Publication (1991–2024)
# ============================================================

library(ggplot2)

# 1️⃣ Your real data
data <- data.frame(
  Year = c(1991, 1992, 1993, 1994, 1995, 1996, 1997, 1998, 1999, 2000, 2001, 2002, 2003, 2004, 2005, 2006, 2007, 2008, 2009, 2010, 2011, 2012, 2013, 2014, 2015, 2016, 2017, 2018, 2019, 2020, 2021, 2022, 2023, 2024),
  MeanTCperArt = c(171.00, 13.33, 115.00, 54.20, 24.60, 8.00, 60.50, 341.33, 95.43, 69.00, 94.14, 57.25, 86.75, 67.91, 335.90, 59.41, 28.42, 217.10, 86.24, 163.77, 113.13, 138.96, 118.91, 166.50, 46.42, 61.11, 81.65, 71.68, 118.91, 35.44, 75.47, 13.81, 13.88, 26.58),
  N = c(2, 3, 1, 5, 5, 3, 2, 3, 7, 6, 7, 8, 16, 23, 21, 34, 24, 29, 41, 53, 46, 49, 55, 56, 64, 63, 65, 72, 69, 88, 119, 156, 143, 187),
  MeanTCperYear = c(4.89, 0.39, 3.48, 1.69, 0.79, 0.27, 2.09, 12.19, 3.53, 2.65, 3.77, 2.39, 3.77, 3.09, 16.00, 2.97, 1.50, 12.06, 5.07, 10.24, 7.54, 9.93, 9.15, 13.88, 4.22, 6.11, 9.07, 8.96, 16.99, 5.91, 15.09, 3.45, 4.63, 13.29),
  CitableYears = c(35, 34, 33, 32, 31, 30, 29, 28, 27, 26, 25, 24, 23, 22, 21, 20, 19, 18, 17, 16, 15, 14, 13, 12, 11, 10, 9, 8, 7, 6, 5, 4, 3, 2)
)

# Calculate Citations per Year of Publication (MeanTCperArt / CitableYears)
data$CitationsPerYear <- data$MeanTCperArt / data$CitableYears

# 2️⃣ Create the dual-axis figure
ggplot(data, aes(x = Year)) +
  geom_col(aes(y = N, fill = "Publication Number"),
           width = 0.7, color = "black") +
  geom_line(aes(y = CitationsPerYear * 10, color = "Citations Per Year"), size = 1.5) +
  geom_point(aes(y = CitationsPerYear * 10, color = "Citations Per Year"), size = 2.8) +
  
  scale_y_continuous(
    name = "Publication Number",
    sec.axis = sec_axis(~ . / 10, name = "Citations Per Year")
  ) +
  
  scale_x_continuous(
    breaks = data$Year,  # Show every year
    labels = data$Year   # Label every year under the columns
  ) +
  
  scale_fill_manual(values = c("Publication Number" = "#006400")) +
  scale_color_manual(values = c("Citations Per Year" = "#FF6600")) +
  
  theme_bw(base_family = "Arial") +
  theme(
    text = element_text(size = 18, family = "Arial"),
    panel.border = element_rect(color = "black", fill = NA, size = 0.8),
    axis.line = element_line(color = "black", size = 0.6),
    panel.grid.major = element_line(color = "gray85", size = 0.4),
    panel.grid.minor = element_blank(),
    axis.title.x = element_text(size = 18, face = "bold", color = "black"),
    axis.title.y = element_text(size = 18, face = "bold", color = "#006400"),
    axis.title.y.right = element_text(size = 18, face = "bold", color = "#FF6600"),
    axis.text.x = element_text(size = 16, color = "black", angle = 45, hjust = 1),
    axis.text.y = element_text(size = 18, color = "black"),
    legend.position = "bottom",
    legend.title = element_blank(),
    legend.text = element_text(size = 18)
  ) +
  labs(x = "Year") +
  guides(fill = guide_legend(override.aes = list(color = NA)))

# 3️⃣ Save as 600-dpi PDF and JPG
ggsave("Annual_Publications_Citations.pdf", width = 8, height = 4.5,
       dpi = 600, device = cairo_pdf)

ggsave("Annual_Publications_Citations.jpg", width = 8, height = 4.5, dpi = 600)
