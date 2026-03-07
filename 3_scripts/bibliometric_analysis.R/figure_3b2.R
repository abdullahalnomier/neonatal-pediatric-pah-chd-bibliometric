

# 1. Load Required Libraries
library(ggplot2)
library(dplyr)
library(readxl)
library(viridis)

# 2. Set file path and load data
path <- "D:/Research02/Data Analysis/Countries_Production_Over_Time_bibliometrix.xlsx"
data <- read_excel(path)

# 3. Clean and Prepare the Data
data$`Publication Year` <- as.numeric(data$`Publication Year`)
data$Publications <- as.numeric(data$Publications)
data <- data %>% filter(!is.na(`Publication Year`) & `Publication Year` <= 2025)
data <- data %>% filter(!is.na(Country))  # Ensure no missing country values

# 4. Sorting: Order countries from highest to lowest publication count
country_order <- data %>%
  group_by(Country) %>%
  summarise(Total = sum(Publications, na.rm = TRUE)) %>%
  arrange(desc(Total)) %>%  # Order countries from highest to lowest publications
  pull(Country)

data$Country <- factor(data$Country, levels = country_order)  # Reorder countries based on publication count

# 5. Build the Plot (Professional design without border and with full grid)
p <- ggplot(data, aes(x = `Publication Year`, y = Country, size = Publications, color = Publications)) +
  
  # Plot the bubbles
  geom_point(alpha = 0.85, shape = 16) +
  
  # Use professional color scale (Magma)
  scale_color_viridis_c(option = "magma", direction = -1, name = "Count") +
  
  # Adjust bubble sizes accurately (from 5 to 150)
  scale_size_area(
    max_size = 18, 
    name = "Publication Scale",
    breaks = c(5, 10, 20, 30, 40, 50, 75, 100, 125, 150),
    labels = c("5", "10", "20", "30", "40", "50", "75", "100", "125", "150+")
  ) +
  
  # Adjust the axes (each year will have a grid line)
  scale_x_continuous(breaks = seq(min(data$`Publication Year`), 2025, by = 1)) +
  
  labs(x = "Year of Publication", y = NULL) +
  
  # Customize theme (remove border and display grids)
  theme_minimal() + 
  theme(
    text = element_text(family = "Arial", size = 18, face = "bold"),  # Apply Arial font, size 18, bold
    axis.text.x = element_text(angle = 45, hjust = 1, color = "black"),
    axis.text.y = element_text(color = "black"),
    
    # Remove the outer border (No Border)
    panel.border = element_blank(),  # Remove border
    
    # Enable and clarify the inner grid (major grid lines)
    panel.grid.major = element_line(color = "gray92", linewidth = 0.6),  # Main grid lines
    panel.grid.minor = element_blank(),  # Remove minor grid lines to reduce clutter
    
    # Keep only axis lines
    axis.line = element_blank(),  # Remove axis lines completely
    
    legend.position = "right",
    legend.title = element_text(size = 12, face = "bold"),
    plot.margin = margin(10, 10, 10, 10)
  )

# 6. Save the image in high resolution (TIFF & PDF)
current_date <- Sys.Date()
file_name_pdf <- paste0("D:/Research02/Final_Bubble_Plot_NoBorder_", current_date, ".pdf")
ggsave(file_name_pdf, plot = p, device = grDevices::cairo_pdf, width = 14, height = 9)

file_name_tiff <- paste0("D:/Research02/Final_Bubble_Plot_NoBorder_", current_date, ".tiff")
ggsave(file_name_tiff, plot = p, device = "tiff", dpi = 600, width = 14, height = 9, compression = "lzw")

# Display the plot
print(p)



# 3️⃣ Save the figure as 600-dpi PDF and JPG in the specified directory
ggsave("D:/Research02/data-analysis-result/Figure5.pdf", width = 12, height = 6.5,
       dpi = 600, device = cairo_pdf)
ggsave("D:/Research02/data-analysis-result/Figure5.jpg", width = 12, height = 6.5, dpi = 600)



























# 1. Load Required Libraries
library(ggplot2)
library(dplyr)
library(readxl)
library(viridis)

# 2. Set file path and load data
path <- "D:/Research02/Data Analysis/Countries_Production_Over_Time_bibliometrix.xlsx"
data <- read_excel(path)

# 3. Clean and Prepare the Data
data$`Publication Year` <- as.numeric(data$`Publication Year`)
data$Publications <- as.numeric(data$Publications)
data <- data %>% filter(!is.na(`Publication Year`) & `Publication Year` <= 2025)
data <- data %>% filter(!is.na(Country))  # Ensure no missing country values

# 4. Sorting: Order countries by publication count (highest to lowest)
country_order <- data %>%
  group_by(Country) %>%
  summarise(Total = sum(Publications, na.rm = TRUE)) %>%
  arrange(desc(Total)) %>%  # Order countries from highest to lowest publications
  pull(Country)

data$Country <- factor(data$Country, levels = country_order)  # Reorder countries based on publication count

# 5. Create a color palette for each country (you can customize this)
country_colors <- setNames(
  c("red", "blue", "green", "purple", "orange", "pink", "cyan", "brown", "yellow", "gray"),  # List of colors
  unique(data$Country)  # Assign a color to each unique country
)

# 6. Build the Plot (Professional design without border and with full grid)
p <- ggplot(data, aes(x = `Publication Year`, y = Country, size = Publications, color = Country)) +
  
  # Plot the bubbles
  geom_point(alpha = 0.85, shape = 16) +
  
  # Use the color palette for specific countries
  scale_color_manual(values = country_colors) +
  
  # Adjust bubble sizes accurately (from 5 to 150)
  scale_size_area(
    max_size = 18, 
    name = "Publication Scale",
    breaks = c(5, 10, 20, 30, 40, 50, 75, 100, 125, 150),
    labels = c("5", "10", "20", "30", "40", "50", "75", "100", "125", "150+")
  ) +
  
  # Adjust the axes (each year will have a grid line)
  scale_x_continuous(breaks = seq(min(data$`Publication Year`), 2025, by = 1)) +
  
  labs(x = "Year of Publication", y = NULL) +
  
  # Customize theme (remove border and display grids)
  theme_minimal() + 
  theme(
    text = element_text(family = "Arial", size = 18, face = "bold"),  # Apply Arial font, size 18, bold
    axis.text.x = element_text(angle = 45, hjust = 1, color = "black"),
    axis.text.y = element_text(color = "black"),
    
    # Remove the outer border (No Border)
    panel.border = element_blank(),  # Remove border
    
    # Enable and clarify the inner grid (major grid lines)
    panel.grid.major = element_line(color = "gray92", linewidth = 0.6),  # Main grid lines
    panel.grid.minor = element_blank(),  # Remove minor grid lines to reduce clutter
    
    # Keep only axis lines
    axis.line = element_blank(),  # Remove axis lines completely
    
    legend.position = "right",
    legend.title = element_text(size = 12, face = "bold"),
    plot.margin = margin(10, 10, 10, 10)
  )

# 7. Save the image in high resolution (TIFF & PDF)
current_date <- Sys.Date()
file_name_pdf <- paste0("D:/Research02/Final_Bubble_Plot_NoBorder_", current_date, ".pdf")
ggsave(file_name_pdf, plot = p, device = grDevices::cairo_pdf, width = 14, height = 9)

file_name_tiff <- paste0("D:/Research02/Final_Bubble_Plot_NoBorder_", current_date, ".tiff")
ggsave(file_name_tiff, plot = p, device = "tiff", dpi = 600, width = 14, height = 9, compression = "lzw")

# Display the plot
print(p)



# 3️⃣ Save the figure as 600-dpi PDF and JPG in the specified directory
ggsave("D:/Research02/data-analysis-result/Figure5a.pdf", width = 12, height = 6.5,
       dpi = 600, device = cairo_pdf)
ggsave("D:/Research02/data-analysis-result/Figure5a.jpg", width = 12, height = 6.5, dpi = 600)



