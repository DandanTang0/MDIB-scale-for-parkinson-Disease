# ---------------------------------------------------------------------------- #
# Run Exploratory Factor Analysis for the PD paper
# ---------------------------------------------------------------------------- #

# ---------------------------------------------------------------------------- #
# Notes ----
# ---------------------------------------------------------------------------- #

# Before running this script:
# 1. Restart R.
# 2. Set the working directory to the project root folder.
# 3. Make sure the PD data preparation scripts export PD-labeled objects.

# ---------------------------------------------------------------------------- #
# Check R version and load packages ----
# ---------------------------------------------------------------------------- #

source("./code/1a_define_functions.R")
source("./code/4a_define_efa_functions.R")

groundhog_day <- version_control()

pkgs <- c("psych", "lavaan")
groundhog.library(pkgs, groundhog_day)

set.seed(1234)

# ---------------------------------------------------------------------------- #
# Import PD data ----
# ---------------------------------------------------------------------------- #

load("./data/further_clean/mdib_pd_dat.RData")
load("./data/helper/mdib_dat_items.RData")
load("./data/helper/mdib_item_map.RData")

stopifnot(exists("mdib_pd_dat"))
stopifnot(exists("mdib_dat_items"))
stopifnot(exists("mdib_item_map"))

# ---------------------------------------------------------------------------- #
# Prepare baseline MDIB item data ----
# ---------------------------------------------------------------------------- #

mdib_items <- c(mdib_dat_items$mdib_ben, mdib_dat_items$mdib_neg)

mdib_bl <- mdib_pd_dat[
  mdib_pd_dat$redcap_event_name == "baseline_arm_1",
  mdib_items
]

# Order columns by meaning and then domain, using the predefined item map.
mdib_item_map <- mdib_item_map[order(mdib_item_map$meaning, mdib_item_map$domain), ]

mdib_bl <- mdib_bl[
  match(mdib_item_map$items_rename, names(mdib_bl))
]

stopifnot(ncol(mdib_bl) == 36)
stopifnot(all(names(mdib_bl) == mdib_item_map$items_rename))

# Confirm the expected EFA analysis sample size, that all values are in the
# expected range, and that the imported baseline MDIB item data are complete.
expected_efa_n <- 82

stopifnot(nrow(mdib_bl) == length(unique(mdib_pd_dat$record_id)))
stopifnot(all(range(mdib_bl, na.rm = TRUE) == c(0, 4)))
stopifnot(sum(is.na(mdib_bl)) == 0)
stopifnot(nrow(mdib_bl) == expected_efa_n)

# ---------------------------------------------------------------------------- #
# Define output paths ----
# ---------------------------------------------------------------------------- #

efa_path <- "./results/efa_pd/"
make_dir(efa_path)

# ---------------------------------------------------------------------------- #
# Step 1: Inspect item distributions ----
# ---------------------------------------------------------------------------- #

dist_path <- file.path(efa_path, "dist")
make_dir(dist_path)

export_item_distributions(
  df = mdib_bl,
  path = dist_path,
  filename_stem = "all36"
)

plot_item_hists(
  df = mdib_bl,
  path = dist_path,
  filename_stem = "all36"
)

# Items with empty categories:
# - mdib_ben_int_remember_1c: no responses of 0
# - mdib_neg_ext_server_2a: no responses of 4

# Responses were ordinal (0–4), and several negative items were strongly
# skewed toward the lowest categories. We therefore used polychoric
# correlations for parallel analysis and WLSMV estimation for the EFAs.
# ---------------------------------------------------------------------------- #
# Step 2: Parallel analysis for all 36 MDIB items ----
# ---------------------------------------------------------------------------- #

all_items_path <- file.path(efa_path, "all36")
all_pa_path <- file.path(all_items_path, "pa")

pa_all_minres <- run_pa_poly(
  df = mdib_bl,
  path = all_pa_path,
  filename_stem = "all36",
  fm = "minres",
  n_iter = 100
)

pa_all_ml <- run_pa_poly(
  df = mdib_bl,
  path = all_pa_path,
  filename_stem = "all36",
  fm = "ml",
  n_iter = 100
)

pa_all_decision <- summarize_pa_decision(
  pa_minres = pa_all_minres,
  pa_ml = pa_all_ml,
  path = all_pa_path,
  filename_stem = "all36"
)

# ---------------------------------------------------------------------------- #
# Step 3: WLSMV EFAs for all 36 MDIB items ----
# ---------------------------------------------------------------------------- #

mdib_bl_ord <- make_ordered_mdib(mdib_bl)

fits_all_36 <- run_wlsmv_efas(
  df_ord = mdib_bl_ord,
  nfactors = pa_all_decision$candidate_nfactors,
  path = file.path(all_items_path, "efa"),
  filename_stem = "all36"
)

# The 36-rating analyses broadly separated negative and benign ratings,
# but the distinction between internal and external threats among the
# negative ratings varied across solutions. Because negative interpretation
# bias was our primary focus, we examined that distinction in the 12
# negative ratings.

# ---------------------------------------------------------------------------- #
# Step 4: Restrict to the 12 theorized negative bias items ----
# ---------------------------------------------------------------------------- #
# The 36-rating analyses broadly separated negative and benign ratings,
# but the distinction between internal and external threats among the
# negative ratings varied across solutions. Because negative interpretation
# bias was our primary focus, we examined that distinction in the 12
# negative ratings.

mdib_bl_neg_12 <- mdib_bl[, grepl("^mdib_neg", names(mdib_bl)), drop = FALSE]

stopifnot(ncol(mdib_bl_neg_12) == 12)

export_item_distributions(
  df = mdib_bl_neg_12,
  path = dist_path,
  filename_stem = "neg12"
)

plot_item_hists(
  df = mdib_bl_neg_12,
  path = dist_path,
  filename_stem = "neg12"
)

# ---------------------------------------------------------------------------- #
# Step 5: Parallel analysis for the 12 negative bias items ----
# ---------------------------------------------------------------------------- #

neg_12_path <- file.path(efa_path, "neg12")
neg_12_pa_path <- file.path(neg_12_path, "pa")

pa_neg_12_minres <- run_pa_poly(
  df = mdib_bl_neg_12,
  path = neg_12_pa_path,
  filename_stem = "neg12",
  fm = "minres",
  n_iter = 100
)

pa_neg_12_ml <- run_pa_poly(
  df = mdib_bl_neg_12,
  path = neg_12_pa_path,
  filename_stem = "neg12",
  fm = "ml",
  n_iter = 100
)

pa_neg_12_decision <- summarize_pa_decision(
  pa_minres = pa_neg_12_minres,
  pa_ml = pa_neg_12_ml,
  path = neg_12_pa_path,
  filename_stem = "neg12"
)

# ---------------------------------------------------------------------------- #
# Step 6: WLSMV EFAs for the 12 negative bias items ----
# ---------------------------------------------------------------------------- #

mdib_bl_neg_12_ord <- make_ordered_mdib(mdib_bl_neg_12)

fits_neg_12 <- run_wlsmv_efas(
  df_ord = mdib_bl_neg_12_ord,
  nfactors = pa_neg_12_decision$candidate_nfactors,
  path = file.path(neg_12_path, "efa"),
  filename_stem = "neg12"
)

# Save the complete baseline 12-negative-item data used in the EFA

save(
  mdib_bl_neg_12,
  file = "./data/further_clean/mdib_bl_neg_12_pd.RData"
)

save(
  mdib_bl_neg_12_ord,
  file = "./data/further_clean/mdib_bl_neg_12_ord_pd.RData"
)

# ---------------------------------------------------------------------------- #
# Step 7: Original item-removal sequence ----
# ---------------------------------------------------------------------------- #
# Principal-component parallel analysis suggested one component. Under
# the preregistered ±1 rule, we examined both one- and two-factor solutions.
# In the primary oblimin analysis, the two-factor solution had a higher CFI
# and lower RMSEA and showed a more interpretable internal/external pattern.
# Overall fit was still suboptimal, but that pattern guided the item review.

# The sequence starts with the two most problematic items:
# - mdib_neg_ext_server_2a: external item that loaded with internal items.
# - mdib_neg_int_remember_1b: item that did not load saliently on either factor.
#
# Step 2 gives the 10-item scoring solution, retaining mdib_neg_int_email_6b.
# Step 3 examines whether also removing 6b, which had a moderate cross-loading
# in the geomin rotation, improves the solution.

original_order <- c(
  "mdib_neg_ext_server_2a",
  "mdib_neg_int_remember_1b",
  "mdib_neg_int_email_6b"
)

run_removal_sequence(
  df = mdib_bl_neg_12,
  sequence_name = "original",
  removal_order = original_order,
  base_path = efa_path
)

# ---------------------------------------------------------------------------- #
# Step 8: Sensitivity analyses of all remaining item-removal sequences ----
# ---------------------------------------------------------------------------- #

# Evaluate all five remaining possible removal sequences for the three items
# considered in the original analysis. Names indicate the order of removal.

removal_sequences <- list(
  "1b_6b_2a" = c(
    "mdib_neg_int_remember_1b",
    "mdib_neg_int_email_6b",
    "mdib_neg_ext_server_2a"
  ),
  "2a_6b_1b" = c(
    "mdib_neg_ext_server_2a",
    "mdib_neg_int_email_6b",
    "mdib_neg_int_remember_1b"
  ),
  "6b_2a_1b" = c(
    "mdib_neg_int_email_6b",
    "mdib_neg_ext_server_2a",
    "mdib_neg_int_remember_1b"
  ),
  "1b_2a_6b" = c(
    "mdib_neg_int_remember_1b",
    "mdib_neg_ext_server_2a",
    "mdib_neg_int_email_6b"
  ),
  "6b_1b_2a" = c(
    "mdib_neg_int_email_6b",
    "mdib_neg_int_remember_1b",
    "mdib_neg_ext_server_2a"
  )
)

removal_path <- file.path(efa_path, "rm_seq")

for (sequence_name in names(removal_sequences)) {
  run_removal_sequence(
    df = mdib_bl_neg_12,
    sequence_name = sequence_name,
    removal_order = removal_sequences[[sequence_name]],
    base_path = removal_path
  )
}

# For scoring, we retained the 10 items left after removing 2a and then 1b:
# six external-threat items and four internal-threat items. In that solution,
# 6b loaded primarily on the intended internal factor. Its external loading
# exceeded .30 only under geomin (.308). Removing 6b slightly increased CFI,
# increased RMSEA, made the chi-square test significant again, and left
# only three internal items. We therefore retained 6b for scoring.
# The alternative removal sequences further supported this decision.
