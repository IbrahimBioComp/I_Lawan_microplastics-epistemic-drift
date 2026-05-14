# ==============================================================================
# SCRIPT 03: MICRO-LEVEL INFERENTIAL MODELLING & VISUALISATION (FIGURES 3 & 4)
# PROJECT: Epistemic Drift and The Matthew Effect in Environmental Science
# ==============================================================================

# 1. Load Required Libraries
# ------------------------------------------------------------------------------
library(nlme)      # Core engine for Log-Normal Linear Mixed Models
library(dplyr)
library(ggplot2)
library(ggeffects) # For extracting predicted marginal effects
library(viridis)   # Colourblind-friendly palettes
library(scales)
library(here)

# 2. Import Validated Active Citation Economy Dataset
# ------------------------------------------------------------------------------
cat("Loading active citation economy matrix (N = 84,614)...\n")
dataset_active <- read.csv(here("data", "processed", "processed_truncated_84614.csv"))

# Verify N = 84,614
if(nrow(dataset_active) != 84614) {
  warning(paste("Dataset N does not equal 84,614. Current N =", nrow(dataset_active)))
}

# 3. Factor Structuring & Mathematical Preparation
# ------------------------------------------------------------------------------
cat("Applying factor structures and centring temporal vectors...\n")

# Assign categorical reference level (Target = Microplastics)
dataset_active$group <- as.factor(dataset_active$group)
dataset_active$group <- relevel(dataset_active$group, ref = "Target")

# Centre the temporal variable (Year 0 = 2010) to give intercept mathematical meaning
dataset_active$year_centred <- dataset_active$year - 2010

# Execute log-transformation of the dependent variable
dataset_active$log_citations <- log(dataset_active$citation_count)

# Final strict data sanitisation prior to model execution
dataset_clean <- dataset_active %>%
  filter(is.finite(log_citations), !is.na(journal), !is.na(group))

# 4. Log-Normal Linear Mixed Model Execution
# ------------------------------------------------------------------------------
cat("Executing Log-Normal LMM with Random Intercept (Journal)...\n")

model_lognormal_nlme <- lme(
  fixed = log_citations ~ group * year_centred, 
  random = ~ 1 | journal, 
  data = dataset_clean
)

cat("\n--- MODEL SUMMARY OUTPUT ---\n")
print(summary(model_lognormal_nlme))

# ------------------------------------------------------------------------------
# 5. FIGURE 3: THE TRAJECTORY PLOT (Log-Scaled Geometric Means)
# ------------------------------------------------------------------------------
cat("\nGenerating Figure 3 (Trajectory Plot)...\n")

predicted_citations_nlme <- ggpredict(model_lognormal_nlme, terms = c("year_centred [all]", "group"))

plot_trajectories <- ggplot(predicted_citations_nlme, aes(x = x + 2010, y = exp(predicted), color = group, fill = group)) +
  geom_line(linewidth = 1.2) +
  geom_ribbon(aes(ymin = exp(conf.low), ymax = exp(conf.high)), alpha = 0.2, color = NA) +
  scale_color_viridis(discrete = TRUE, labels = c("Microplastics", "Deoxygenation", "Nutrient Loading", "Pharmaceuticals")) +
  scale_fill_viridis(discrete = TRUE, labels = c("Microplastics", "Deoxygenation", "Nutrient Loading", "Pharmaceuticals")) +
  scale_y_log10(labels = label_comma()) +
  labs(x = "Publication Year", y = "Predicted Citation Count (Geometric Mean, Log10 Scale)") +
  theme_classic() +
  theme(
    legend.title = element_blank(),
    legend.position = c(0.85, 0.8), 
    text = element_text(size = 12, colour = "black"),
    axis.text = element_text(colour = "black")
  )

ggsave(here("outputs", "Figure_3_Citation_Trajectories.png"), plot = plot_trajectories, width = 10, height = 6, dpi = 300)
ggsave(here("outputs", "Figure_3_Citation_Trajectories.tiff"), plot = plot_trajectories, width = 10, height = 6, dpi = 300, compression = "lzw")

# ------------------------------------------------------------------------------
# 6. FIGURE 4: THE FOREST PLOT (Geometric Mean Ratios)
# ------------------------------------------------------------------------------
cat("\nGenerating Figure 4 (Forest Plot of GMRs)...\n")

coeffs <- summary(model_lognormal_nlme)$tTable
plot_df <- data.frame(
  Term = rownames(coeffs),
  Estimate = coeffs[, "Value"],
  StdError = coeffs[, "Std.Error"],
  p_value = coeffs[, "p-value"]
)

plot_df <- plot_df[plot_df$Term != "(Intercept)", ]
plot_df$GMR <- exp(plot_df$Estimate)
plot_df$Conf_Low <- exp(plot_df$Estimate - 1.96 * plot_df$StdError)
plot_df$Conf_High <- exp(plot_df$Estimate + 1.96 * plot_df$StdError)

plot_df$Label <- c("Deoxygenation", "Nutrient Loading", "Pharmaceuticals", "Publication Year (Baseline Decay)", "Deox × Year", "Nutrient × Year", "Pharm × Year")
plot_df$Colour_Group <- c("#31688E", "#35B779", "#FDE725", "#000000", "#31688E", "#35B779", "#FDE725")
plot_df$Label <- factor(plot_df$Label, levels = rev(plot_df$Label))

plot_forest <- ggplot(plot_df, aes(x = GMR, y = Label)) +
  geom_vline(xintercept = 1, linetype = "dashed", color = "red", linewidth = 0.8) +
  geom_errorbarh(aes(xmin = Conf_Low, xmax = Conf_High, color = Colour_Group), height = 0.2, linewidth = 1) +
  geom_point(aes(color = Colour_Group), size = 4) +
  scale_color_identity() + 
  scale_x_log10(breaks = c(0.01, 0.05, 0.1, 0.5, 1, 1.5, 2), labels = label_comma()) +
  geom_text(aes(label = sprintf("%.2f ***", GMR)), vjust = -1.2, size = 4, colour = "black") +
  labs(x = "Geometric Mean Ratio (Log10 Scale)\n<-- Citation Penalty | Citation Premium -->", y = "") +
  theme_classic() +
  theme(text = element_text(size = 12, colour = "black"), axis.text = element_text(colour = "black"))

ggsave(here("outputs", "Figure_4_GMR_Forest_Plot.png"), plot = plot_forest, width = 10, height = 6, dpi = 300)
ggsave(here("outputs", "Figure_4_GMR_Forest_Plot.tiff"), plot = plot_forest, width = 10, height = 6, dpi = 300, compression = "lzw")

cat("Script 03 execution complete.\n")

