# Jaspreet Singh
# IST421
# Final Poster Project


# Dataset - https://catalog.data.gov/dataset/recalls-data
# Download the unzipped file and load into environment

library(RColorBrewer) # Let's keep this so you can add in your colors
library(readr)
library(ggplot2)
library(tidyverse)
library(lubridate)
library(scales)
library(reshape2)
library(ggpubr) 
library(gridGraphics)

# Loading the dataset
reliability <- read.csv("C:/Users/jaspr/Downloads/Recalls_Data.csv")

str(reliability)

# renaming the columns in the dataset so its easier to work with
reliability <- reliability %>%
  rename(
    report_date = Report.Received.Date,
    manufacturer = Manufacturer,
    component = Component,
    recall_type = Recall.Type,
    affected = Potentially.Affected
  )

# converting dates
reliability$report_date <- mdy(reliability$report_date)
reliability$year <- year(reliability$report_date)

# Filtering dataset to only focus on recall types that are vehicles not equipment
reliability <- reliability %>%
  filter(recall_type == "Vehicle")

# Removing non-car manufacturers from the dataset
reliability <- reliability %>%
  filter(!manufacturer %in% c(
    "Forest River, Inc.",
    "Daimler Trucks North America, LLC",
    "Mack Trucks, Inc.",
    "PACCAR Incorporated",
    "Blue Bird Body Company",
    "International Motors, LLC",
    "FREIGHTLINER LLC",
    "INTERNATIONAL TRUCK & ENGINE CORPORATION",
    "Jayco, Inc."
  ))

# Focusing on only the top 10 car brands
top_brands <- reliability %>%
  count(manufacturer, sort = TRUE) %>%
  slice_head(n = 10)

# The main columns I will be using have no blanks
# The data is clean and ready to use for plotting
colSums(is.na(reliability))

# removing column that is completely blank and won't be used
# cleaner data
reliability <- reliability %>%
  select(-Completion.Rate....Blank...Not.Reported.)

# Changing the Manufacturer Names
# Changing names to simpler ones for readability
# Editing the names for the top_brands since I'm using these for plotting
# To use mutate properly had to use library stringr
reliability <- reliability %>%
  mutate(manufacturer = case_when(
    str_detect(manufacturer, "General Motors") ~ "GM",
    str_detect(manufacturer, "Ford") ~ "Ford",
    str_detect(manufacturer, "Chrysler") ~ "Chrysler",
    str_detect(manufacturer, "Volkswagen") ~ "Volkswagen",
    str_detect(manufacturer, "BMW") ~ "BMW",
    str_detect(manufacturer, "Mercedes") ~ "Mercedes",
    str_detect(manufacturer, "Honda") ~ "Honda",
    str_detect(manufacturer, "Nissan") ~ "Nissan",
    str_detect(manufacturer, "Toyota") ~ "Toyota",
    str_detect(manufacturer, "Hyundai") ~ "Hyundai",
    TRUE ~ manufacturer
  ))


# Plot 1

top_brands <- c("GM", "Ford", "Volkswagen", "BMW", "Mercedes",
                "Toyota", "Honda", "Nissan", "Hyundai")
brand_colors <- c(
  "GM"         = "#0033A0",  # GM blue
  "Ford"       = "#003478",  # Ford dark blue - darkened to separate from GM
  "Volkswagen" = "#00B0F0",  # VW lightened to a bright blue to separate from navy brands
  "BMW"        = "#6ECFF6",  # BMW lightened to sky blue
  "Mercedes"   = "#737373",  # Mercedes medium grey
  "Toyota"     = "#EB0A1E",  # Toyota red
  "Honda"      = "#FF6B35",  # Honda shifted to orange-red to separate from Toyota
  "Nissan"     = "#8B0000",  # Nissan darkened to deep red/maroon
  "Hyundai"    = "#002C5F"   # Hyundai dark navy
)



# Change the dataset to only have recalls for the vehicles that are the top brands
reliability <- reliability %>%
  filter(manufacturer %in% top_brands)

# Plot 1
plot1 <- reliability %>%
  count(manufacturer, sort = TRUE) %>%
  ggplot(aes(x = reorder(manufacturer, n), y = n, fill = manufacturer)) +
  geom_col(color = "black", width = 0.7) +
  geom_text(aes(label = n), hjust = -0.15, fontface = "bold", size = 4) +
  coord_flip() +
  labs(
    title = "Which Car Brands Have The Most Recalls?",
    subtitle = "Comparing Recall Frequency Across Top Car Manufacturers in the U.S.",
    x = "Manufacturer",
    y = "Total Number of Recalls"
  ) +
  scale_fill_manual(values = brand_colors) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold"),
    axis.title = element_text(face = "bold"),
    legend.position = "none"
  )

plot1



# Plot 2
# New Plot 2
# Classify components as Serious or Minor
serious_components <- c(
  "AIR BAGS",
  "ELECTRICAL SYSTEM",
  "SERVICE BRAKES, HYDRAULIC",
  "FUEL SYSTEM, GASOLINE",
  "POWER TRAIN",
  "SEAT BELTS",
  "SERVICE BRAKES"
)

plot2 <- reliability %>%
  mutate(severity = ifelse(component %in% serious_components, "Serious", "Minor")) %>%
  count(manufacturer, severity) %>%
  group_by(manufacturer) %>%
  mutate(proportion = n / sum(n)) %>%
  ungroup() %>%
  ggplot(aes(x = reorder(manufacturer, proportion * (severity == "Serious")),
             y = proportion,
             fill = severity)) +
  geom_col(width = 0.7, color = "black") +
  coord_flip() +
  scale_fill_manual(
    values = c("Serious" = "#c0392b", "Minor" = "#bdc3c7"),
    labels = c("Serious" = "Serious (Airbags, Brakes, Electrical, Fuel)",
               "Minor" = "Minor (Lighting, Visibility, Other)")
  ) +
  scale_y_continuous(labels = percent_format()) +
  labs(
    title = "Which Brands Have the Most Serious Recalls?",
    subtitle = "Proportion of serious vs. minor recalls per manufacturer",
    x = "Manufacturer",
    y = "Proportion of Recalls",
    fill = "Recall Severity"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold"),
    axis.title = element_text(face = "bold"),
    legend.position = "bottom",
    legend.title = element_text(face = "bold")
  )

plot2





# Plot 3
# New Plot 3
# Heatmap of serious component recalls by brand

plot3 <- reliability %>%
  filter(component %in% serious_components) %>%
  count(manufacturer, component) %>%
  ggplot(aes(x = manufacturer, y = component, fill = n)) +
  geom_tile(color = "white", linewidth = 0.8) +
  geom_text(aes(label = n), color = "white", fontface = "bold", size = 3.5) +
  labs(
    title = "Which Serious Problems Keep Coming Back?",
    subtitle = "Recall counts for safety-critical components across top car manufacturers",
    x = "Manufacturer",
    y = "Component",
    fill = "Number of Recalls"
  ) +
  scale_fill_gradient(low = "#fee0d2", high = "#a50f15") +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold"),
    axis.title = element_text(face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "right"
  )

plot3




# New Plot 4
# American vs Foreign brand recall trends over time

# Classify brands as American or Foreign
reliability <- reliability %>%
  mutate(origin = case_when(
    manufacturer %in% c("GM", "Ford") ~ "American",
    TRUE ~ "Foreign"
  ))

plot4 <- reliability %>%
  count(year, origin) %>%
  ggplot(aes(x = year, y = n, color = origin, group = origin)) +
  geom_line(linewidth = 1.5) +
  geom_smooth(aes(fill = origin), alpha = 0.15, method = "loess", se = TRUE) +
  annotate("text", x = 2014, y = max(reliability %>% count(year, origin) %>% pull(n)) * 0.95,
           label = "Takata Airbag\nRecall Peak", size = 3.5, fontface = "bold", color = "black") +
  annotate("segment", x = 2014, xend = 2014,
           y = max(reliability %>% count(year, origin) %>% pull(n)) * 0.88,
           yend = max(reliability %>% count(year, origin) %>% pull(n)) * 0.75,
           arrow = arrow(length = unit(0.2, "cm")), color = "black") +
  scale_color_manual(
    values = c("American" = "#E63946", "Foreign" = "#0033A0"),
    labels = c("American" = "American (GM, Ford)", 
               "Foreign" = "Foreign (BMW, Honda, Hyundai, Mercedes, Nissan, Toyota, VW)")
  ) +
  scale_fill_manual(
    values = c("American" = "#E63946", "Foreign" = "#0033A0"),
    guide = "none"
  ) +
  scale_y_continuous(
    breaks = seq(0, 150, by = 10),
    labels = function(x) paste0(x)
  ) +
  labs(
    title = "Are American Brands Getting Better or Worse Over Time?",
    subtitle = "Annual recall trends comparing American vs. foreign car manufacturers",
    x = "Year",
    y = "Number of Recall Filings Per Year",
    color = "Brand Origin",
    caption = "Note: Each unit represents one official NHTSA recall filing, not the number of vehicles affected."
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold"),
    axis.title = element_text(face = "bold"),
    legend.position = "bottom",
    legend.title = element_text(face = "bold"),
    plot.caption = element_text(color = "grey50", size = 9, hjust = 0)
  )

plot4



# Plot 5
# Average vehicles affected per recall by brand
plot5 <- reliability %>%
  group_by(manufacturer) %>%
  summarise(avg_affected = mean(affected, na.rm = TRUE)) %>%
  ggplot(aes(x = reorder(manufacturer, avg_affected), 
             y = avg_affected, 
             fill = manufacturer)) +
  geom_col(color = "black", width = 0.7) +
  geom_text(aes(label = scales::comma(round(avg_affected))), 
            hjust = -0.15, fontface = "bold", size = 4) +
  coord_flip() +
  scale_fill_manual(values = brand_colors) +
  scale_y_continuous(
    labels = scales::comma,
    expand = expansion(mult = c(0, 0.15))
  ) +
  labs(
    title = "When a Brand Recalls, How Many Vehicles Are Affected?",
    subtitle = "Average number of vehicles affected per recall filing by manufacturer",
    x = "Manufacturer",
    y = "Avg. Vehicles Affected Per Recall",
    caption = "Note: Higher values indicate larger scale recalls on average."
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold"),
    axis.title = element_text(face = "bold"),
    legend.position = "none",
    plot.caption = element_text(color = "grey50", size = 9, hjust = 0)
  )

plot5
