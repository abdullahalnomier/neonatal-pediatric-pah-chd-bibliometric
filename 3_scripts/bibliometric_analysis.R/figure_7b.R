# ==========================================
# 1) Load Libraries
# ==========================================
if (!require("ggplot2")) install.packages("ggplot2")
if (!require("dplyr")) install.packages("dplyr")
if (!require("readxl")) install.packages("readxl")

library(ggplot2)
library(dplyr)
library(readxl)

# ==========================================
# 2) Read Data from Your Path
# ==========================================
path <- "D:/Research02/Data Analysis/Author-pro-times.xlsx"
df <- read_excel(path, sheet = 1)

# Clean names (to ensure match with the plot)
df$Author <- gsub(",", "", df$Author)

# Select the authors that appeared in your original image (or most important authors)
# Ivy D. Dunbar, Abman Steven H, Berger Rolf M. F
target_authors <- c("IVY D. DUNBAR", "ABMAN STEVEN H", "BERGER ROLF M. F")
df_plot <- df %>% filter(toupper(Author) %in% target_authors)

# ==========================================
# 3) Build the Plot (Exactly Matching the Image)
# ==========================================
p_final_style <- ggplot(df_plot, aes(x = year, y = NP, color = Author, group = Author)) +
  
  # Draw connecting lines between years (thick and professional)
  geom_line(linewidth = 1.8, alpha = 0.9) +
  
  # Draw points (circles) above the lines
  geom_point(size = 5, stroke = 1.5, shape = 21, fill = "white") +
  
  # Use dark and medium blue shades (same colors as the image)
  scale_color_manual(values = c("#1B4F72", "#2E86C1", "#5DADE2")) +
  
  # Clean horizontal axis as in your image
  scale_x_continuous(breaks = seq(min(df$year), max(df$year), by = 1)) +
  
  # Titles with the same academic font style
  labs(title = "Annual Scientific Production (NP) per Author",
       subtitle = "Analysis of production dynamics over the study period",
       x = "Year",
       y = "Number of Publications (NP)") +
  
  # Clean formatting (White Background / No Grid)
  theme_minimal(base_size = 14) +
  theme(
    text = element_text(face = "bold", family = "sans"),
    plot.title = element_text(size = 20, color = "#1B4F72", hjust = 0),
    plot.subtitle = element_text(size = 12, color = "grey40", margin = margin(b=20)),
    axis.line = element_line(color = "black", linewidth = 0.8), # Add axis line
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(), # Remove vertical grid lines
    panel.grid.major.y = element_line(color = "grey95"), # Keep only horizontal grid lines
    legend.position = "bottom",
    plot.margin = margin(30, 30, 30, 30)
  )

# ==========================================
# 4) Save Image at 600 DPI
# ==========================================
output_path <- "D:/Research02/Data Analysis/Exact_Match_Production_600DPI.png"
ggsave(output_path, plot = p_final_style, width = 16, height = 9, dpi = 600, bg = "white")

# Display the plot
print(p_final_style)