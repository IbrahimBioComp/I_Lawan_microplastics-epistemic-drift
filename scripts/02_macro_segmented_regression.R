# ==============================================================================
# SCRIPT 02: MACRO-LEVEL SEGMENTED REGRESSION & VISUALISATION (FIGURE 2)
# PROJECT: Epistemic Drift and The Matthew Effect in Environmental Science
# ==============================================================================

# 1. Load Required Libraries
# ------------------------------------------------------------------------------
library(segmented)
library(ggplot2)
library(tidyr)
library(dplyr)
library(here)

# 2. Import and Process Macro-Volume Dataset
# ------------------------------------------------------------------------------
cat("Importing raw macro-level publication volumes...\n")

# Dynamically load the raw CSV export
df_macro <- read_csv(here("data", "raw", "raw_macro_volumes.csv"), show_col_types = FALSE)

# Standardise column names, filter boundaries, and force chronological order
df_macro <- df_macro %>%
  clean_names() %>%
  rename(
    Year = year,
    Microplastics = microplastics,
    Deoxygenation = deoxygenation,
    Nutrient_Loading = nutrient_loading,
    Pharmaceuticals = pharmaceuticals
  ) %>%
  filter(Year >= 2010 & Year <= 2025) %>%
  arrange(Year) # CRITICAL FIX: Forces ascending chronological order

# Export this strictly formatted dataset to the processed folder
write_csv(df_macro, here("data", "processed", "processed_macro_volumes.csv"))

# 3. Segmented Time-Series Regression (Target: Microplastics)
# ------------------------------------------------------------------------------
cat("Executing Segmented Regression Analysis...\n")

# Fit the base linear model
lin_mp <- lm(Microplastics ~ Year, data = df_macro)

# Execute Davies' Test to mathematically confirm the existence of a breakpoint
cat("\n--- DAVIES' TEST FOR SIGNIFICANCE ---\n")
print(davies.test(lin_mp, seg.Z = ~Year))

# Execute Segmented Regression (Providing 2015 as the initial algorithmic guess)
seg_mp <- segmented(lin_mp, seg.Z = ~Year, psi = 2015)

cat("\n--- SUMMARY & BREAKPOINT ESTIMATE ---\n")
print(summary(seg_mp))

cat("\n--- PRE- AND POST-BREAKPOINT SLOPES ---\n")
print(slope(seg_mp))

# 4. Data Transformation for ggplot2
# ------------------------------------------------------------------------------
cat("\nPreparing data for Figure 2 Visualisation...\n")

df_long <- pivot_longer(
  df_macro, 
  cols = c("Microplastics", "Deoxygenation", "Nutrient_Loading", "Pharmaceuticals"),
  names_to = "Topic", 
  values_to = "Count"
)

# Clean up the labels for the legend
df_long$Topic <- gsub("_", " ", df_long$Topic)

# 5. Generate Figure 2
# ------------------------------------------------------------------------------
p <- ggplot(df_long, aes(x = Year, y = Count, colour = Topic, linetype = Topic)) +
  geom_line(linewidth = 1.2) +
  geom_point(data = subset(df_long, Topic == "Microplastics"), size = 2) +
  
  # Insert vertical marker for the 2020 intersection point
  geom_vline(xintercept = 2020, linetype = "dotted", colour = "black", linewidth = 0.8) +
  annotate("text", x = 2019.5, y = 5000, label = "Intersection (2020)", angle = 90, size = 4) +
  
  # Enforce Axis Breaks 
  scale_x_continuous(breaks = seq(2010, 2026, by = 2)) +
  scale_y_continuous(breaks = seq(0, 7000, by = 1000)) +
  
  # Colourblind-friendly Hex Palette
  scale_colour_manual(values = c(
    "Microplastics" = "#D55E00",      
    "Deoxygenation" = "#0072B2",      
    "Nutrient Loading" = "#009E73",   
    "Pharmaceuticals" = "#CC79A7"     
  )) +
  scale_linetype_manual(values = c(
    "Microplastics" = "solid",
    "Deoxygenation" = "dashed",
    "Nutrient Loading" = "dashed",
    "Pharmaceuticals" = "dashed"
  )) +
  
  labs(
    title = "Scientometric Publication Trends (2010 to 2025)",
    subtitle = "Comparative analysis of Microplastics versus established ecological stressors",
    x = "Publication Year",
    y = "Annual Document Count",
    colour = "Research Topic",
    linetype = "Research Topic"
  ) +
  theme_classic(base_size = 14) +
  theme(
    legend.position = c(0.15, 0.85),
    legend.background = element_rect(colour = "black", fill = "white", linewidth = 0.5),
    panel.grid.major.y = element_line(colour = "grey90"),
    plot.title = element_text(face = "bold")
  )

# 6. Export Publication-Ready Figures
# ------------------------------------------------------------------------------
cat("Exporting Figure 2 to /outputs/ folder...\n")

# PNG for quick viewing/web
ggsave(here("outputs", "Figure_2_Scientometric_Trends.png"), plot = p, width = 10, height = 6, dpi = 300)

# TIFF format (Required by many Q1 Journals for final production)
ggsave(here("outputs", "Figure_2_Scientometric_Trends.tiff"), plot = p, width = 10, height = 6, dpi = 300, compression = "lzw")

cat("Script 02 execution complete.\n")

