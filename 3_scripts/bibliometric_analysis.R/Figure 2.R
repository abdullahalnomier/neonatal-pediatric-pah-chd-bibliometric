



# Load required libraries
library(ggplot2)
library(dplyr)
library(scales)
library(tidyverse)

# 1️⃣ Your Data
data <- data.frame(
  Year = 2010:2025,
  Annual.Publication.Number = c(168,163,187,224,212,230,262,245,282,
                                280,305,428,431,381,407,387),
  Annual.Citation.Number = c(83,530,1240,2000,2850,3600,4595,5500,7100,
                             9700,11670,12750,12200,12755,14270,14100)
)

# 2️⃣ Data-driven scaling factor (Reviewer-proof)
scale_factor <- max(data$Annual.Publication.Number) / max(data$Annual.Citation.Number)

# 3️⃣ Dual-axis plot with LOESS
ggplot(data, aes(x = Year)) +
  
  # Publications (bars)
  geom_col(aes(y = Annual.Publication.Number, fill = "Annual Publication Number"),
           width = 0.7, color = "black") +
  
  # Citations (points + line)
  geom_line(aes(y = Annual.Citation.Number * scale_factor, color = "Citations"), size = 1.5) +
  geom_point(aes(y = Annual.Citation.Number * scale_factor, color = "Citations"), size = 3.0) +
  
  # LOESS smoothing (span = 0.7)
  geom_smooth(aes(y = Annual.Citation.Number * scale_factor), method = "loess",
              span = 0.7, se = TRUE, color = "#800080", linetype = "dashed", size = 1.2) +
  
  # Dual Y-axis
  scale_y_continuous(
    name = "Annual Publication Number",
    sec.axis = sec_axis(~ . / scale_factor, name = "Annual Citation Number",
                        breaks = c(0, 5000, 9000, 12000, 15000))
  ) +
  
  scale_x_continuous(breaks = 2010:2025) +
  
  scale_fill_manual(values = c("Annual Publication Number" = "#006400")) +  # Dark Green for publications
  scale_color_manual(values = c("Citations" = "#FF6600", "LOESS" = "#32CD32")) +  # Green for LOESS and Orange for citations
  
  theme_bw(base_family = "Arial") +
  theme(
    text = element_text(size = 18, face = "bold"),  # Set text size to 16, bold, Arial
    panel.border = element_blank(),  # Removed the border around the plot
    axis.title.y = element_text(color = "#006400", size = 18, face = "bold"),
    axis.title.y.right = element_text(color = "#FF6600", size = 18, face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1, size = 18, face = "bold", color = "black"),  # Axis text size 18, bold, black
    axis.text.y = element_text(size = 18, face = "bold", color = "black"),  # Y-axis text size 18, bold, black
    legend.position = "bottom",
    legend.title = element_blank(),
    legend.text = element_text(size = 18, face = "bold")  # Legend text size 18, bold
  ) +
  labs(x = "Year") +
  guides(fill = guide_legend(override.aes = list(color = NA))) +
  
  # Add annotations for LOESS smoothing details (R² and Span) on the left of the figure
  annotate("text", 
           x = min(data$Year) + 1,  # Position the annotation on the left
           y = max(data$Annual.Publication.Number) * 0.9,  # Adjust y-axis position to fit
           label = "LOESS Smoothing:\nLOESS R² = 0.8096\nSpan = 0.6",
           hjust = 0,  # Align to the left
           vjust = 1,
           size = 5,
           family = "Arial",
           fontface = "italic",
           color = "black")

# Add annotations for LOESS smoothing details (R² and Span) on the left of the figure
annotate("text", 
         x = min(data$Year) + 1,  # Position the annotation on the left
         y = max(data$Annual.Publication.Number) * 0.9,  # Adjust y-axis position to fit
         label = "LOESS Smoothing:\nLOESS R² = 0.8096\nSpan = 0.6",
         hjust = 0,  # Align to the left
         vjust = 1,
         size = 18,  # Set font size to 16 (size 6 in ggplot2 is approx. 16px)
         family = "Arial",
         fontface = "bold",
         color = "black")


# 3️⃣ Save the figure as 600-dpi PDF and JPG in the specified directory
ggsave("D:/Research02/data-analysis-result/Figure1.pdf", width = 8, height = 4.5,
       dpi = 600, device = cairo_pdf)
ggsave("D:/Research02/data-analysis-result/Figure1.jpg", width = 8, height = 4.5, dpi = 600)










