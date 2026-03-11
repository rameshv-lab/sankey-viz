# Load necessary libraries
library(tidyverse)
library(readxl)
# 1. Install and load the library
if (!require("networkD3")) install.packages("networkD3")
library(networkD3)
library(dplyr)
if (!require("here")) install.packages("here")
library(here)

#path <- "Baseline_Endline_CGI.xlsx"
df <- read_excel(here("data", "Baseline_Endline_CGI.xlsx"), sheet = "Sheet1")

# 2. Define the "Pass" criteria strings exactly as they appear in your data
story_label <- "Story ( Std II level text)"
math_label  <- "Division"

# 3. Add the pass/fail columns using case_when
df_processed <- df %>%
  mutate(
    # Logic for Baseline
    pass_baseline = case_when(
      English_Baseline == story_label & 
        Hindi_Baseline   == story_label & 
        Math_Baseline    == math_label    ~ "PASS",
      TRUE                              ~ "FAIL"
    ),
    
    # Logic for Endline
    pass_endline = case_when(
      English_Endline == story_label & 
        Hindi_Endline   == story_label & 
        Math_Endline    == math_label    ~ "PASS",
      TRUE                             ~ "FAIL"
    )
  )


# 1. Calculate the flow counts
links <- df_processed %>%
  group_by(pass_baseline, pass_endline) %>%
  summarise(value = n(), .groups = 'drop') %>%
  rename(source = pass_baseline, target = pass_endline)

# 2. Create the labels with counts and percentages
# Baseline side (Left)
baseline_labels <- df_processed %>%
  group_by(pass_baseline) %>%
  summarise(n = n()) %>%
  mutate(label = paste0(pass_baseline, " (B): ", n, " (", round(n/sum(n)*100, 1), "%)"))

# Endline side (Right)
endline_labels <- df_processed %>%
  group_by(pass_endline) %>%
  summarise(n = n()) %>%
  mutate(label = paste0(pass_endline, " (E): ", n, " (", round(n/sum(n)*100, 1), "%)"))

# 3. Build the Node data frame for networkD3
nodes <- data.frame(
  name = c(
    baseline_labels$label[baseline_labels$pass_baseline == "FAIL"],
    baseline_labels$label[baseline_labels$pass_baseline == "PASS"],
    endline_labels$label[endline_labels$pass_endline == "FAIL"],
    endline_labels$label[endline_labels$pass_endline == "PASS"]
  )
)

# 4. Map the links to the new labeled nodes
links$IDsource <- match(
  ifelse(links$source == "FAIL", baseline_labels$label[1], baseline_labels$label[2]), 
  nodes$name) - 1

links$IDtarget <- match(
  ifelse(links$target == "FAIL", endline_labels$label[1], endline_labels$label[2]), 
  nodes$name) - 1

# 5. Render the diagram
sankeyNetwork(Links = links, Nodes = nodes,
              Source = "IDsource", Target = "IDtarget",
              Value = "value", NodeID = "name", 
              fontSize = 13, nodeWidth = 40, iterations = 0)
# 1. Install and load the library
if (!require("htmlwidgets")) install.packages("htmlwidgets")
library(htmlwidgets)

# Save the plot to the main folder
# 'selfcontained = TRUE' ensures all JS/CSS is inside the one file
saveWidget(sankey_plot, "index.html", selfcontained = TRUE)
