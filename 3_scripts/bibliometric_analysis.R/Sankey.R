# Install required packages if not installed
packages_needed <- c("networkD3", "dplyr", "tidyr", "htmlwidgets", "webshot")
install.packages(packages_needed[!packages_needed %in% installed.packages()])

# Load libraries
library(networkD3)
library(dplyr)
library(tidyr)
library(htmlwidgets)

# 1) Load the data from the provided file path
file_path <- "D:/Research02/Data Analysis/Word.xlsx"  # Your file path
df <- read_excel(file_path)

# 2) Create your data directly in the code (based on your provided data)
cat("Data loaded successfully!\n")
cat("Years:", min(df$Year), "to", max(df$Year), "\n")
cat("Number of keywords:", ncol(df)-1, "\n")
cat("\nFirst few rows:\n")
print(head(df))

# 3) Transform data for Sankey
# Create periods (optional - you can keep years or group them)
df <- df %>% 
  mutate(Period = case_when(
    Year <= 2015 ~ "2010-2015",
    Year <= 2020 ~ "2016-2020",
    TRUE ~ "2021-2025"
  ))

# Aggregate by period
df_period <- df %>%
  group_by(Period) %>%
  summarise(across(-Year, sum)) %>%
  pivot_longer(cols = -Period, names_to = "Keyword", values_to = "Value")

# 4) Prepare nodes and links for networkD3
# Create nodes (all unique keywords and periods)
keywords <- unique(df_period$Keyword)
periods <- unique(df_period$Period)

# Combine all nodes (periods first, then keywords)
nodes <- data.frame(name = c(periods, keywords))

# Create links
links <- data.frame()

for(p in periods) {
  period_data <- df_period %>% filter(Period == p)
  
  for(i in 1:nrow(period_data)) {
    # Source is the period (index in nodes)
    source_idx <- which(nodes$name == p) - 1  # zero-based for networkD3
    
    # Target is the keyword (index in nodes)
    target_idx <- which(nodes$name == period_data$Keyword[i]) - 1
    
    # Value is the frequency
    value <- period_data$Value[i]
    
    # Add to links
    links <- rbind(links, data.frame(
      source = source_idx,
      target = target_idx,
      value = value
    ))
  }
}

# 5) Create the Sankey diagram
sankey <- sankeyNetwork(
  Links = links,
  Nodes = nodes,
  Source = "source",
  Target = "target",
  Value = "value",
  NodeID = "name",
  fontSize = 12,
  nodeWidth = 30,
  nodePadding = 20,
  units = "Frequency",
  sinksRight = FALSE,
  iterations = 32,
  fontFamily = "Arial",
  colourScale = JS("d3.scaleOrdinal(d3.schemeCategory10)")
)

# 6) Customize with JavaScript for better appearance
sankey <- htmlwidgets::onRender(sankey, '
  function(el) {
    d3.select(el).selectAll(".node text")
      .style("font-size", "12px")
      .style("font-weight", "bold")
      .style("fill", "#2C3E50");
  }
')

# 7) Display the Sankey
print(sankey)

# 8) Save as HTML (interactive)
saveWidget(sankey, "D:/Research02/Data Analysis/Sankey_Interactive.html", selfcontained = TRUE)

# 9) Alternative: Use ggalluvial for static publication-quality figure
library(ggplot2)
library(ggalluvial)
library(RColorBrewer)

# Prepare data for ggalluvial
df_gg <- df %>% 
  pivot_longer(cols = -c(Year, Period), names_to = "Keyword", values_to = "Freq") %>%
  group_by(Period, Keyword) %>%
  summarise(Freq = sum(Freq), .groups = "drop") %>%
  # Keep top keywords to avoid overcrowding
  group_by(Keyword) %>%
  mutate(TotalFreq = sum(Freq)) %>%
  ungroup() %>%
  arrange(desc(TotalFreq)) %>%
  filter(TotalFreq > 500)  # Adjust threshold as needed

# Create ggalluvial plot
p_gg <- ggplot(df_gg,
               aes(x = Period, 
                   y = Freq, 
                   stratum = Keyword, 
                   alluvium = Keyword, 
                   fill = Keyword, 
                   label = Keyword)) +
  geom_alluvium(aes(fill = Keyword), 
                alpha = 0.7, 
                width = 1/4, 
                knot.pos = 0.3,
                color = "white", 
                linewidth = 0.2) +
  geom_stratum(width = 1/4, 
               color = "grey30", 
               fill = "white", 
               alpha = 0.9) +
  geom_text(stat = "stratum", 
            aes(label = after_stat(stratum)), 
            size = 3, 
            fontface = "bold") +
  scale_fill_manual(values = colorRampPalette(brewer.pal(12, "Set3"))(length(unique(df_gg$Keyword)))) +
  labs(title = "THEMATIC EVOLUTION IN PEDIATRIC PAH-CHD RESEARCH",
       subtitle = "Keyword Trajectories (2010-2025)",
       x = "TIME PERIOD", 
       y = "FREQUENCY") +
  theme_minimal(base_size = 14) +
  theme(
    legend.position = "none",
    panel.grid = element_blank(),
    axis.text.x = element_text(size = 12, face = "bold", color = "#1B4F72"),
    plot.title = element_text(hjust = 0.5, face = "bold", size = 18),
    plot.subtitle = element_text(hjust = 0.5, size = 12)
  )

# Save ggalluvial plot
ggsave("D:/Research02/Data Analysis/Sankey_Static.png", 
       plot = p_gg, 
       width = 14, 
       height = 8, 
       dpi = 600,
       bg = "white")

print(p_gg)