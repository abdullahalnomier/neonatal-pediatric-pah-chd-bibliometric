# ==========================================
# 1) Load Required Libraries
# ==========================================
if(!require(tidyverse)) install.packages("tidyverse")
if(!require(readxl)) install.packages("readxl")
if(!require(RColorBrewer)) install.packages("RColorBrewer")
if(!require(viridis)) install.packages("viridis")

library(tidyverse)
library(readxl)
library(RColorBrewer)
library(viridis)

# ==========================================
# 2) Import Data from Your Path
# ==========================================
data_path <- "D:/Research02/Data Analysis/Affiliation.xlsx"
df_raw <- read_excel(data_path)

# ==========================================
# 3) Clean Data and Group - Without Merging Institutions
# ==========================================
df_clean <- df_raw %>%
  group_by(Affiliation, Year) %>%
  summarise(Articles = sum(Articles, na.rm = TRUE), .groups = 'drop') %>%
  filter(Year >= 2010 & Year <= 2025)

# ==========================================
# 4) Order Institutions from Weakest to Strongest
# ==========================================
df_clean <- df_clean %>%
  mutate(Affiliation = fct_reorder(Affiliation, Articles, .fun = sum)) %>%
  arrange(Articles)  # Weakest at top, strongest at bottom

# --- Heatmap Design ---
p3 <- ggplot(df_clean, aes(x = factor(Year), y = Affiliation, fill = Articles)) +
  geom_tile(color = "white") +
  scale_fill_viridis(option = "C", direction = -1) +
  geom_text(aes(label = Articles), size = 3) +
  theme_minimal() +
  labs(title = "Research Intensity Heatmap", x = "Year", y = "Institution") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# ==========================================
# 5) Save Results at High Quality (600 DPI)
# ==========================================
ggsave("Heatmap_Plot.png", p3, width = 12, height = 8, dpi = 600)

# Display plot in R Studio
print(p3)