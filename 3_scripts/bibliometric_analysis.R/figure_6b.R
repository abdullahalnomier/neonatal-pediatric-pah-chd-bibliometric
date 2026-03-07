# ==========================================
# 1) Load Required Libraries
# ==========================================
if(!require(tidyverse)) install.packages("tidyverse")
if(!require(readxl)) install.packages("readxl")
if(!require(viridis)) install.packages("viridis")

library(tidyverse)
library(readxl)
library(viridis)

# ==========================================
# 2) Import Data from Your Path
# ==========================================
data_path <- "D:/Research02/Data Analysis/Affiliation.xlsx"
df_raw <- read_excel(data_path)

# ==========================================
# 3) Clean Data and Order Institutions from Weakest to Strongest
# ==========================================
df_clean <- df_raw %>%
  group_by(Affiliation, Year) %>%
  summarise(Articles = sum(Articles, na.rm = TRUE), .groups = 'drop') %>%
  filter(Year >= 2010 & Year <= 2025) %>%
  # Important step: Order names based on total article count for organized heatmap
  mutate(Affiliation = fct_reorder(Affiliation, Articles, .fun = sum)) %>%
  # Reverse institution order so weakest starts at top
  arrange(Articles) 

# ==========================================
# 4) Create Enhanced Design: Heatmap
# ==========================================
p3 <- ggplot(df_clean, aes(x = factor(Year), y = Affiliation, fill = Articles)) +
  geom_tile(color = "white", linewidth = 0.2) +  # Draw tiles with thin white borders
  scale_fill_viridis_c(option = "plasma", direction = 1, name = "Count") +  # Professional color gradient
  geom_text(aes(label = Articles), size = 3, 
            color = ifelse(df_clean$Articles > max(df_clean$Articles)/2, "white", "black")) +  # Add numbers
  labs(
    title = "Research Intensity Heatmap (2010 - 2025)",
    subtitle = "Institutions ordered from lowest (top) to highest (bottom) productivity",
    x = "Publication Year",
    y = "Research Institution",
    caption = "Data Source: Bibliometric Analysis | Visualization: R Studio"
  ) +
  theme_minimal(base_family = "sans") +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    axis.text.x = element_text(angle = 45, hjust = 1, size = 10),
    axis.text.y = element_text(size = 10, face = "italic"),
    panel.grid = element_blank(),
    legend.position = "right",
    legend.height = unit(1.5, "cm")
  )

# ==========================================
# 5) Save Result at Publication Quality (600 DPI)
# ==========================================
ggsave("Heatmap_Publication_Ready_Reversed.png", p3, width = 14, height = 8, dpi = 600)

# Display plot in R Studio
print(p3)