# =============================================================================
# 07 - SENSITIVITY ANALYSIS: desiccation models with the driest site removed
# =============================================================================

library(tidyverse)
library(ape)
library(phytools)
library(brms)
library(tidybayes)

if (!dir.exists("modelResults")) dir.create("modelResults")

# load unscaled data

mdf_raw <- read.csv("data/melanism_modelDF.csv") %>%
  mutate(sppSite = paste(SpeciesName, IL_Site, sep = "_"))

# join HSV lightness values 
hsv <- read.csv("data/melanism_HSV.csv")
mdf_raw <- left_join(mdf_raw, hsv)

# identify and drop the driest site

site_sm <- mdf_raw %>%
  distinct(IL_Site, meanSoilMoisture) %>%
  arrange(meanSoilMoisture)

cat("\n--- Site-level soil moisture (ascending); driest site is row 1 ---\n")
print(site_sm)

dry_site <- site_sm$IL_Site[1]
cat(sprintf("\nDropping driest site: %s (meanSoilMoisture = %.2f)\n",
            dry_site, site_sm$meanSoilMoisture[1]))

mdf <- mdf_raw %>% filter(IL_Site != dry_site)

cat(sprintf("Observations: %d -> %d  |  Sites: %d -> %d  |  Species: %d -> %d\n",
            nrow(mdf_raw), nrow(mdf),
            n_distinct(mdf_raw$IL_Site),  n_distinct(mdf$IL_Site),
            n_distinct(mdf_raw$SpeciesName), n_distinct(mdf$SpeciesName)))

# re-standardize predictors on the data without driest site

mdf <- mdf %>%
  mutate(
    AnnualPrecipitation = as.numeric(scale(AnnualPrecipitation)),
    meanSoilMoisture    = as.numeric(scale(meanSoilMoisture)),
    meanVPD             = as.numeric(scale(meanVPD)),
    MajorAxis_Dorsal    = as.numeric(scale(MajorAxis_Dorsal))
  )

# Phylogeny added
tree <- read.tree("data/Tree.DNA.droppedseqs.newick")

strip_subspecies <- function(x) {
  words <- str_split(x, " ")
  map_chr(words, ~ if (length(.x) >= 3) paste(.x[1], .x[2]) else paste(.x, collapse = " "))
}

mdf <- mdf %>% mutate(SpeciesName_match = strip_subspecies(SpeciesName))

tree$tip.label.clean <- tree$tip.label %>%
  str_replace("_[0-9]+$", "") %>%
  str_replace_all("_", " ")

tip_df <- tibble(tip.label = tree$tip.label,
                 tip.label.clean = tree$tip.label.clean) %>%
  group_by(tip.label.clean) %>% slice(1) %>% ungroup()

mdf_species <- tibble(SpeciesName_match = unique(mdf$SpeciesName_match))

missing_from_tree <- mdf_species %>%
  filter(!SpeciesName_match %in% tip_df$tip.label.clean)
if (nrow(missing_from_tree) > 0) {
  message("Species not matched after subspecies stripping:")
  print(missing_from_tree)
} else message("All species matched successfully.")

species_to_tip <- tip_df %>%
  filter(tip.label.clean %in% mdf_species$SpeciesName_match) %>%
  select(SpeciesName_match = tip.label.clean, tip.label)

mdf <- mdf %>% left_join(species_to_tip, by = "SpeciesName_match")

tree_pruned <- keep.tip(tree, species_to_tip$tip.label)
tree_pruned$tip.label <- tree_pruned$tip.label %>%
  str_replace("_[0-9]+$", "") %>%
  str_replace_all("_", " ")

stopifnot(all(unique(mdf$SpeciesName_match) %in% tree_pruned$tip.label))

A <- ape::vcv.phylo(tree_pruned, corr = TRUE)

# refit desiccatation models
bayes_priors <- c(
  prior(normal(130, 40),  class = Intercept),
  prior(normal(0,  20),   class = b),
  prior(exponential(0.1), class = sd),
  prior(exponential(0.1), class = sigma)
)

cat("\nFitting DORSAL desiccation model (dry site removed)...\n")
bayes_dorsal_noDry <- brm(
  formula = HSV_V_dorsal ~
    AnnualPrecipitation + meanSoilMoisture + meanVPD + MajorAxis_Dorsal +
    MajorAxis_Dorsal:meanVPD + MajorAxis_Dorsal:meanSoilMoisture +
    (1 | gr(SpeciesName_match, cov = A)) + (1 | IL_Site),
  data = mdf, data2 = list(A = A), family = gaussian(),
  prior = bayes_priors, chains = 4, cores = 4, iter = 4000, warmup = 1000,
  control = list(adapt_delta = 0.95, max_treedepth = 12), seed = 42,
  file = "modelResults/bayes_dorsal_desiccation_noDrySite"
)

cat("\nFitting VENTRAL desiccation model (dry site removed)...\n")
bayes_ventral_noDry <- brm(
  formula = HSV_V_ventral ~
    AnnualPrecipitation + meanSoilMoisture + meanVPD + MajorAxis_Dorsal +
    MajorAxis_Dorsal:meanVPD + MajorAxis_Dorsal:meanSoilMoisture +
    (1 | gr(SpeciesName_match, cov = A)) + (1 | IL_Site),
  data = mdf, data2 = list(A = A), family = gaussian(),
  prior = bayes_priors, chains = 4, cores = 4, iter = 4000, warmup = 1000,
  control = list(adapt_delta = 0.95, max_treedepth = 12), seed = 42,
  file = "modelResults/bayes_ventral_desiccation_noDrySite"
)

# summarise model ouput of new fit
summarise_posterior <- function(fit, model_name) {
  as_draws_df(fit) %>%
    select(starts_with("b_")) %>%
    pivot_longer(everything(), names_to = "parameter", values_to = "value") %>%
    group_by(parameter) %>%
    summarise(
      median   = median(value),
      lower_95 = quantile(value, 0.025),
      upper_95 = quantile(value, 0.975),
      pd       = pmax(mean(value > 0), mean(value < 0)),
      .groups  = "drop"
    ) %>%
    mutate(model = model_name)
}

posterior_noDry <- bind_rows(
  summarise_posterior(bayes_dorsal_noDry,  "dorsal_noDry"),
  summarise_posterior(bayes_ventral_noDry, "ventral_noDry")
)

write_csv(posterior_noDry, "modelResults/bayesian_posterior_desiccation_noDrySite.csv")

# --- Full-data reference values (from bayesian_posterior_summaries.csv) -------
full_ref <- tribble(
  ~model,   ~parameter,                             ~median_full, ~lo_full, ~hi_full, ~pd_full,
  "dorsal", "b_meanSoilMoisture",                     1.75,  -0.11,  3.76, 0.97,
  "dorsal", "b_meanSoilMoisture:MajorAxis_Dorsal",    0.04,  -0.51,  0.59, 0.56,
  "dorsal", "b_meanVPD",                              0.83,  -1.20,  2.82, 0.80,
  "dorsal", "b_meanVPD:MajorAxis_Dorsal",             1.23,   0.46,  2.00, 1.00,
  "dorsal", "b_MajorAxis_Dorsal",                    -2.77,  -3.79, -1.77, 1.00,
  "dorsal", "b_AnnualPrecipitation",                 -0.12,  -2.23,  2.01, 0.55,
  "ventral","b_meanSoilMoisture",                     1.69,  -0.72,  4.02, 0.93,
  "ventral","b_meanSoilMoisture:MajorAxis_Dorsal",   -0.79,  -1.46, -0.11, 0.99,
  "ventral","b_meanVPD",                             -0.12,  -2.60,  2.19, 0.54,
  "ventral","b_meanVPD:MajorAxis_Dorsal",             0.36,  -0.55,  1.29, 0.78,
  "ventral","b_MajorAxis_Dorsal",                    -0.78,  -2.00,  0.45, 0.89,
  "ventral","b_AnnualPrecipitation",                 -0.87,  -3.47,  1.61, 0.76
)

comparison <- posterior_noDry %>%
  mutate(surface = str_remove(model, "_noDry")) %>%
  left_join(full_ref, by = c("surface" = "model", "parameter")) %>%
  mutate(
    dir_full  = if_else(median_full > 0, "+", "-"),
    dir_noDry = if_else(median    > 0, "+", "-"),
    direction_same = dir_full == dir_noDry
  ) %>%
  select(surface, parameter,
         median_full, lo_full, hi_full, pd_full,
         median, lower_95, upper_95, pd,
         direction_same) %>%
  arrange(surface, parameter)

cat("\n=== FULL DATA vs DRY-SITE-REMOVED (direction, pd, 95% CrI) ===\n")
print(as.data.frame(comparison), digits = 3)
write_csv(comparison, "modelResults/drySite_sensitivity_comparison.csv")

# --- Focused readout on the key soil-moisture terms --------------------------
cat("\n--- KEY SOIL-MOISTURE TERMS (reduced model) ---\n")
posterior_noDry %>%
  filter(parameter %in% c("b_meanSoilMoisture",
                          "b_meanSoilMoisture:MajorAxis_Dorsal")) %>%
  mutate(across(where(is.numeric), ~round(.x, 3))) %>%
  print()

cat("\nDone. Outputs written to modelResults/:\n",
    " - bayes_dorsal_desiccation_noDrySite.rds / bayes_ventral_desiccation_noDrySite.rds\n",
    " - bayesian_posterior_desiccation_noDrySite.csv\n",
    " - drySite_sensitivity_comparison.csv\n")
