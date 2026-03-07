





# Load required libraries
library(ggplot2)
library(dplyr)
library(rnaturalearth)
library(rnaturalearthdata)
library(sf)
library(ggrepel)

# 1️⃣ Your Data (Use "United States of America" for the merge to work)
data <- data.frame(
  country = c("United States of America", "China", "Canada", "United Kingdom", "Japan", "Germany", 
              "Netherlands", "Italy", "India", "Australia"),
  publications = c(1543, 513, 205, 190, 178, 171, 147, 140, 125, 116)
)

# 2️⃣ Load world map
world <- ne_countries(scale = "medium", returnclass = "sf")

# 3️⃣ Merge data with the world map
map_data <- left_join(world, data, by = c("name" = "country"))

# 4️⃣ Define color scale (Updated limits to include 1543)
color_palette <- scale_fill_gradient(
  low = "#B3D9FF",   # Light blue
  high = "#FF5733",  # Red-Orange
  na.value = "gray90", 
  name = "Publication Number",
  limits = c(100, 1600), # Includes the high USA value
  breaks = seq(0, 1600, by = 400)
)

# 5️⃣ Build map
p <- ggplot(data = map_data) +
  geom_sf(aes(fill = publications), color = "white", size = 0.15) + 
  color_palette + 
  
  # 6️⃣ Labels: Logic to change "United States of America" to "USA"
  geom_text_repel(
    data = subset(map_data, !is.na(publications)),
    aes(label = ifelse(name == "United States of America", "USA", name), 
        geometry = geometry),
    stat = "sf_coordinates",
    size = 7, family = "Arial", fontface = "bold", color = "black",
    max.overlaps = Inf
  ) +
  
  # 7️⃣ Theme and Layout
  theme_void() + 
  theme(
    text = element_text(family = "Arial", size = 18, face = "bold"),
    legend.position = "bottom",
    legend.key.width = unit(2.8, "cm"),
    panel.background = element_rect(fill = "white", color = NA)
  )

# 9️⃣ Display
print(p)




# 3️⃣ Save the figure as 600-dpi PDF and JPG in the specified directory
ggsave("D:/Research02/data-analysis-result/Figure1.pdf", width = 8, height = 4.5,
       dpi = 600, device = cairo_pdf)
ggsave("D:/Research02/data-analysis-result/Figure1.jpg", width = 8, height = 4.5, dpi = 600)


