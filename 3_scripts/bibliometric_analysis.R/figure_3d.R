# ==========================================
# 1) Load Libraries
# ==========================================
library(ggplot2)
library(dplyr)
library(tidyr)
library(scales)

# ==========================================
# 2) Prepare Data
# ==========================================
data <- data.frame(
  Country = c("USA", "CHINA", "CANADA", "UNITED KINGDOM", "JAPAN", 
              "GERMANY", "NETHERLANDS", "ITALY", "INDIA", "AUSTRALIA"),
  SCP_percent = c(85.5, 91.1, 52.0, 64.0, 94.9, 58.7, 66.0, 72.3, 84.2, 73.0),
  MCP_percent = c(14.5, 8.9, 48.0, 36.0, 5.1, 41.3, 34.0, 27.7, 15.8, 27.0)
)

# Convert data to long format
plot_data <- data %>%
  pivot_longer(cols = c("SCP_percent", "MCP_percent"), names_to = "Type", values_to = "Percentage") %>%
  mutate(
    # Make SCP the base (bottom) and MCP the top part of the bar
    Type = factor(Type, levels = c("MCP_percent", "SCP_percent")),
    # Order countries: strongest (USA) at bottom, weakest at top
    Country = factor(Country, levels = rev(c("USA", "CHINA", "CANADA", "UNITED KINGDOM", "JAPAN", 
                                             "GERMANY", "NETHERLANDS", "ITALY", "INDIA", "AUSTRALIA")))
  )

# ==========================================
# 3) Academic Colors (Deep Professional Palette)
# ==========================================
academic_colors <- c("SCP_percent" = "#1a4a73", "MCP_percent" = "#d95f02")

# ==========================================
# 4) Create Chart (Final Perfection)
# ==========================================
p_final <- ggplot(plot_data, aes(x = Country, y = Percentage, fill = Type)) +
  # Draw bars with thin white borders to separate colors
  geom_col(width = 0.75, color = "white", linewidth = 0.4) +
  
  # Add percentages (without decimals for clarity)
  geom_text(aes(label = paste0(round(Percentage, 0), "%")), 
            position = position_stack(vjust = 0.5), 
            color = "white", size = 5.5, fontface = "bold", family = "sans") +
  
  coord_flip() +
  
  # Customize colors and legend labels
  scale_fill_manual(
    name = "",
    values = academic_colors,
    labels = c("MCP: Multi-Country Collaboration", "SCP: Single Country Output")
  ) +
  
  # Set axis from 0 to 100 exactly
  scale_y_continuous(expand = c(0, 0), limits = c(0, 100.5), breaks = seq(0, 100, 20)) +
  
  labs(x = "", y = "Percentage of Total Publications (%)") +
  
  # Professional background formatting
  theme_minimal(base_size = 18, base_family = "sans") +
  theme(
    panel.grid.major.y = element_blank(), # Remove horizontal grid lines
    panel.grid.major.x = element_line(color = "grey92", linetype = "dashed"), # Light vertical grid lines
    
    axis.text.y = element_text(face = "bold", color = "black", size = 17, margin = margin(r = 10)),
    axis.text.x = element_text(face = "bold", color = "black"),
    axis.title.x = element_text(face = "bold", size = 18, margin = margin(t = 15)),
    
    legend.position = "top",
    legend.justification = "center",
    legend.text = element_text(size = 15, face = "bold"),
    legend.margin = margin(b = 20),
    
    plot.margin = margin(30, 30, 30, 30)
  )

# ==========================================
# 5) Save at 600 DPI (in your specified path)
# ==========================================
ggsave("D:/Research02/Data Analysis/Country_Collaboration_Final_600DPI.png", 
       p_final, width = 13, height = 9, dpi = 600, bg = "white")

# Display the chart for verification
print(p_final)