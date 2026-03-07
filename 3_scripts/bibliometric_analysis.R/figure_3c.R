# ==========================================
# 1) Load Libraries
# ==========================================
library(ggplot2)
library(dplyr)
library(tidyr)  # Better than reshape2 for handling tidy data

# ==========================================
# 2) Prepare Data (Order by Publications - Strongest at the bottom, weakest at the top)
# ==========================================
data <- data.frame(
  Country = c("USA", "CHINA", "CANADA", "UNITED KINGDOM", "ITALY", "JAPAN", 
              "GERMANY", "NETHERLANDS", "INDIA", "AUSTRALIA"),
  Articles = c(1543, 513, 205, 190, 178, 171, 147, 140, 125, 116),
  H_index = c(120, 35, 65, 65, 35, 80, 70, 40, 25, 45),
  Avg_Citations = c(26.9, 9.1, 29.0, 26.6, 10.6, 45.0, 39.2, 19.4, 6.8, 23.9)
)

# Convert data to long format while maintaining country order
data_long <- data %>%
  pivot_longer(cols = c("Articles", "Avg_Citations", "H_index"), 
               names_to = "Metric", values_to = "Value") %>%
  mutate(
    Country = factor(Country, levels = c("USA", "CHINA", "JAPAN", "GERMANY", "UNITED KINGDOM", 
                                         "CANADA", "ITALY", "NETHERLANDS", "INDIA", "AUSTRALIA")), # Strongest countries at the bottom
    Metric = factor(Metric, levels = c("Articles", "Avg_Citations", "H_index"))
  )

# ==========================================
# 3) Define Professional Colors (Academic Palette)
# ==========================================
color_palette <- c(
  "Articles" = "#1b4f72",      # Dark blue
  "Avg_Citations" = "#e67e22", # Burnt orange
  "H_index" = "#27ae60"        # Dark green
)

# ==========================================
# 4) Build Chart (Grouped Bars for Accuracy)
# ==========================================
p_metrics <- ggplot(data_long, aes(x = Country, y = Value, fill = Metric)) +
  # Use position_dodge to make bars adjacent instead of stacked
  geom_bar(stat = "identity", position = position_dodge(width = 0.8), width = 0.7) +
  
  # Add value labels above bars with precision
  geom_text(aes(label = round(Value, 1)), 
            position = position_dodge(width = 0.8), 
            hjust = -0.2, size = 4.5, fontface = "bold", color = "black") +
  
  coord_flip() + # Make plot horizontal for easier reading of country names
  
  scale_fill_manual(
    values = color_palette,
    labels = c("Total Publications", "Avg. Citations/Article", "H-index")
  ) +
  
  # Use logarithmic scale only if the difference between USA and others is extreme
  # Or use free scale to ensure small values are visible
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) + 
  
  labs(x = NULL, y = "Value (Scale varies by metric)") +
  
  theme_minimal(base_family = "sans") +
  theme(
    text = element_text(size = 18, face = "bold"),
    axis.text = element_text(color = "black", face = "bold"),
    panel.grid.major.y = element_blank(),
    panel.grid.major.x = element_line(color = "grey90", linetype = "dashed"),
    legend.position = "top",
    legend.title = element_blank(),
    plot.margin = margin(20, 40, 20, 20)
  )

# ==========================================
# 5) Save at 600 DPI
# ==========================================
output_path <- "D:/Research02/data-analysis-result/"
if(!dir.exists(output_path)) dir.create(output_path, recursive = TRUE)

ggsave(paste0(output_path, "Figure_MultiMetric_Comparison.jpg"), 
       plot = p_metrics, width = 14, height = 9, dpi = 600)

print(p_metrics)