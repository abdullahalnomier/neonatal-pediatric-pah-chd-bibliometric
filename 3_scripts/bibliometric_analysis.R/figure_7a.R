# ==========================================
# 1) Load Required Libraries
# ==========================================
if (!require("ggplot2")) install.packages("ggplot2")
if (!require("dplyr")) install.packages("dplyr")

library(ggplot2)
library(dplyr)

# ==========================================
# 2) Input Your Data
# ==========================================
data <- data.frame(
  Rank = c(1, 2, 3, 4, 5, 6, 7, 8, 9, 10),
  Author = c("Ivy D. Dunbar", "Abman Steven H", "Berger Rolf M. F", 
             "Gatzoulis Michael A", "Beghetti Maurice", "Hansmann Georg", 
             "Bonnet Damien", "Budts Werner", "Diller Gerhard-Paul", 
             "Dimopoulos Konstantinos"),
  h_index = c(32, 29, 28, 27, 26, 25, 24, 23, 22, 21),
  g_index = c(67, 61, 57, 37, 50, 43, 44, 29, 30, 35),
  m_index = c(1.882, 1.813, 1.647, 1.471, 1.412, 1.412, 1.353, 1.294, 1.235, 1.235),
  TC = c(4641, 3753, 5461, 3280, 10038, 8647, 2009, 1947, 1387, 1304)
)

# Arrange data by h_index (order by impact)
data <- data %>% arrange(desc(h_index)) # Descending order by h_index
data$Author <- factor(data$Author, levels = data$Author)

# ==========================================
# 3) Build Professional Visualization
# ==========================================
p <- ggplot(data, aes(x = h_index, y = Author)) +
  
  # Draw horizontal lines (stems)
  geom_segment(aes(x = 0, xend = h_index, y = Author, yend = Author), 
               color = "grey70", linewidth = 0.8) +
  
  # Draw circles (heads) with color gradient based on Total Citations (TC)
  geom_point(aes(fill = TC), size = 12, shape = 21, color = "white", stroke = 1) +
  
  # Add h-index value inside circles
  geom_text(aes(label = h_index), color = "white", size = 4.5, fontface = "bold") +
  
  # Professional color gradient (from light blue to dark blue for higher TC)
  scale_fill_gradient(low = "#5DADE2", high = "#1B4F72", name = "Total Citations (TC)") +
  
  # Enhance axes and titles
  labs(title = "Authors' Local Impact by H-index",
       subtitle = "Bubbles represent H-index; Color intensity represents Total Citations (TC)",
       x = "Impact Measure: H-index",
       y = "Authors") +
  
  # Final formatting (Clean Academic Theme)
  theme_minimal(base_size = 14) +
  theme(
    text = element_text(face = "bold"),
    plot.title = element_text(hjust = 0, size = 18, margin = margin(b=10)),
    plot.subtitle = element_text(hjust = 0, size = 11, color = "grey40", margin = margin(b=20)),
    panel.grid.major.x = element_line(color = "grey90", linetype = "dashed"),
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_blank(),
    axis.line.x = element_line(color = "black"),
    axis.text = element_text(color = "black"),
    legend.position = "right"
  )

# ==========================================
# 4) Save Chart at High Resolution for Publication
# ==========================================
ggsave("Author_Impact_Professional.png", plot = p, width = 14, height = 8, dpi = 600)

# Display the chart
print(p)