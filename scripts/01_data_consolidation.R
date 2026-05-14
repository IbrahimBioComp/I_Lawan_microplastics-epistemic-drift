# ==============================================================================
# SCRIPT 01: DATA CONSOLIDATION, VALIDATION SAMPLING, AND TRUNCATION
# PROJECT: Epistemic Drift and The Matthew Effect in Environmental Science
# ==============================================================================

# 1. Load Required Libraries
# ------------------------------------------------------------------------------
# NOTE: Ensure the 'here' package is installed. It dynamically anchors paths 
# to the project root, guaranteeing reproducibility across different machines.
library(dplyr)
library(readr)
library(stringr)
library(janitor)
library(here)

# 1. Import Raw Data & Clean Names Immediately (The Critical Fix)
cat("Loading raw Scopus exports...\n")
microplastics <- read_csv(here("data", "raw", "Microplastics.csv"), show_col_types = FALSE) %>% clean_names()
deox          <- read_csv(here("data", "raw", "Controls_A_Deoxygenation.csv"), show_col_types = FALSE) %>% clean_names()
nutrient      <- read_csv(here("data", "raw", "Controls_B_Nutrient_Loading.csv"), show_col_types = FALSE) %>% clean_names()
pharm_b1      <- read_csv(here("data", "raw", "Controls_C_Pharma_part1.csv"), show_col_types = FALSE) %>% clean_names()
pharm_b2      <- read_csv(here("data", "raw", "Controls_C_Pharma_part2.csv"), show_col_types = FALSE) %>% clean_names()
pharm_b3      <- read_csv(here("data", "raw", "Controls_C_Pharma_part3.csv"), show_col_types = FALSE) %>% clean_names()

# 2. Concatenate Sub-Batches
pharmaceuticals <- bind_rows(pharm_b1, pharm_b2, pharm_b3) %>% dplyr::distinct(title, .keep_all = TRUE)

# 3. Assign Categorical Identifiers
microplastics   <- microplastics %>% mutate(research_topic = "Microplastics", group = "Target")
deox            <- deox %>% mutate(research_topic = "Deoxygenation", group = "Control_A")
nutrient        <- nutrient %>% mutate(research_topic = "Nutrient_Loading", group = "Control_B")
pharmaceuticals <- pharmaceuticals %>% mutate(research_topic = "Pharmaceuticals", group = "Control_C")

# 4. Master Dataset Consolidation & Deduplication
cat("Consolidating and deduplicating master matrix...\n")
master_dataset <- bind_rows(microplastics, deox, nutrient, pharmaceuticals) %>%
  dplyr::rename(citation_count = cited_by, journal = source_title) %>%
  dplyr::select(authors, title, year, journal, citation_count, affiliations, abstract, research_topic, group) %>%
  mutate(citation_count = as.numeric(str_replace_all(citation_count, "[^0-9]", ""))) %>%
  mutate(citation_count = coalesce(citation_count, 0)) %>%
  dplyr::distinct(title, year, .keep_all = TRUE) 

# Verify N = 91,009
if(nrow(master_dataset) != 91009) warning("Master Dataset N does not equal 91,009.")

# 5. Extract Validation Subsample (The Henry Protocol)
cat("Executing Henry Protocol programmatic extraction (N=600)...\n")
pool_mp <- master_dataset %>% dplyr::filter(research_topic == "Microplastics")

set.seed(2026)
batch_1 <- pool_mp %>% dplyr::sample_n(100, replace = FALSE) %>% mutate(validation_batch = 1)

pool_mp_rem1 <- pool_mp %>% dplyr::anti_join(batch_1, by = "title")
set.seed(2027)
batches_2_to_5 <- pool_mp_rem1 %>% dplyr::sample_n(400, replace = FALSE) %>% mutate(validation_batch = rep(2:5, each = 100))

pool_mp_rem2 <- pool_mp_rem1 %>% dplyr::anti_join(batches_2_to_5, by = "title")
set.seed(2028)
batch_6 <- pool_mp_rem2 %>% dplyr::sample_n(100, replace = FALSE) %>% mutate(validation_batch = 6)

validation_henry <- bind_rows(batch_1, batches_2_to_5, batch_6) %>%
  dplyr::select(validation_batch, title, year, journal, abstract) %>%
  mutate(manual_relevance_score = NA) 

# 6. Truncate Structural Zeros (Isolate Active Citation Economy)
cat("Executing strict truncation of zero-citation manuscripts...\n")
truncated_active_economy <- master_dataset %>% dplyr::filter(citation_count > 0)

# Verify N = 84,614
if(nrow(truncated_active_economy) != 84614) warning("Truncated Dataset N does not equal 84,614.")

# 7. Export Processed Matrices
cat("Exporting processed datasets...\n")
write_csv(master_dataset, here("data", "processed", "processed_master_91009.csv"))
write_csv(validation_henry, here("data", "processed", "validation_henry_600.csv"))
write_csv(truncated_active_economy, here("data", "processed", "processed_truncated_84614.csv"))

# Export individual validation batches for historical record-keeping
write_csv(batch_1, here("data", "processed", "manual_validation_Batch_1.csv"))
write_csv(batches_2_to_5, here("data", "processed", "manual_validation_Batches_2_to_5.csv"))
write_csv(batch_6, here("data", "processed", "manual_validation_Batch_6.csv"))

cat("Script 01 execution complete.\n")

