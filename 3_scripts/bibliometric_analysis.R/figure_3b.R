# ==========================================
# 1) Load Libraries
# ==========================================
library(ggplot2)
library(dplyr)
library(tidyr)
library(RColorBrewer)

# ==========================================
# 2) Prepare Data (Order by Articles)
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
  pivot_longer(cols = c("Articles", "H_index", "Avg_Citations"), 
               names_to = "Metric", values_to = "Value") %>%
  mutate(
    Country = factor(Country, levels = c("USA", "CHINA", "JAPAN", "GERMANY", "UNITED KINGDOM", 
                                         "CANADA", "ITALY", "NETHERLANDS", "INDIA", "AUSTRALIA")), # Strongest countries at the bottom
    Metric = factor(Metric, levels = c("Articles", "H_index", "Avg_Citations"),
                    labels = c("Publications", "H-Index", "Citations/Art."))
  )

# ==========================================
# 3) Define Professional Colors (Academic Palette)
# ==========================================
color_palette <- brewer.pal(3, "Set1") # Using RColorBrewer for a more accessible palette

# ==========================================
# 4) Build Radial Chart (The Radial Design)
# ==========================================
p_radial <- ggplot(data_long, aes(x = Country, y = Value, fill = Metric)) +
  
  # Draw adjacent bars
  geom_bar(stat = "identity", position = "dodge", width = 0.8, alpha = 0.9) +
  
  # Add numbers above radial bars
  geom_text(aes(label = round(Value, 0)), 
            position = position_dodge(width = 0.8), 
            size = 4.5, fontface = "bold", vjust = -0.5) +
  
  # Convert to polar coordinates (Radial)
  coord_polar() +
  
  # Split by metrics
  facet_wrap(~Metric, scales = "free") +
  
  # Bright and professional colors
  scale_fill_manual(values = color_palette) +
  
  theme_minimal(base_family = "sans") +
  theme(
    text = element_text(size = 14, face = "bold"),
    axis.title = element_blank(),
    axis.text.y = element_blank(), # Remove circle numbers for clarity
    axis.text.x = element_text(size = 10, color = "black"),
    panel.grid.major = element_line(color = "grey90"),
    strip.background = element_rect(fill = "#2c3e50"),
    strip.text = element_text(color = "white", face = "bold", size = 12),
    legend.position = "none"
  )

# ==========================================
# 5) Save with High Resolution (600 DPI)
# ==========================================
ggsave("D:/Research02/data-analysis-result/Figure_Radial_Design.jpg", 
       plot = p_radial, width = 12, height = 12, dpi = 600)

print(p_radial)