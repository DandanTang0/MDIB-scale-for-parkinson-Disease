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

# Confirm that the imported baseline MDIB item data are complete.

# Confirm the expected EFA analysis sample size for the current cleaned PD data
# export.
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

# ---------------------------------------------------------------------------- #
# Step 4: Restrict to the 12 theorized negative bias items ----
# ---------------------------------------------------------------------------- #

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
# Step 7: item-removal sequence
# ---------------------------------------------------------------------------- #
# The sequence starts with the two most consistently problematic items:
# - mdib_neg_ext_server_2a: external item that repeatedly loaded with internal items.
# - mdib_neg_int_remember_1b: nonsalient loading and very low communality.

#
# Step 2 of this sequence gives the balanced 10-item candidate:
# remove mdib_neg_ext_server_2a, and mdib_neg_int_remember_1b retain
# mdib_neg_int_email_6b.
#
# Step 3 gives the stricter 9-item candidate:
# also remove mdib_neg_int_email_6b.

removal_sequences <- list(
  focused = c(
    "mdib_neg_ext_server_2a",
    "mdib_neg_int_remember_1b",
    "mdib_neg_int_email_6b"
  )
)

removal_path <- file.path(efa_path, "orginal_EFA")

for (sequence_name in names(removal_sequences)) {
  run_removal_sequence(
    df = mdib_bl_neg_12,
    sequence_name = sequence_name,
    removal_order = removal_sequences[[sequence_name]],
    base_path = removal_path
  )
}


# ---------------------------------------------------------------------------- #
# Step 8: Sensitivity analysis about choosing item-removal sequences for negative items 
# ---------------------------------------------------------------------------- #

# These sequences are not exhaustive. They are chosen to reflect decision rules
# that can be described in the paper:
#
# Sequence A: Start with the item that did not load saliently on either factor
# (mdib_neg_int_remember_1b), then remove the internal item with a moderate cross-
# loading (mdib_neg_int_email_6b) and the external item with a theory-inconsistent
# loading (mdib_neg_ext_server_2a)
#
# Sequence B: Start with the external item that loaded with the internal factor
# (mdib_neg_ext_server_2a), then remove the internal item with a moderate cross-
# loading (mdib_neg_int_email_6b), and then remove the nonsalient item if still 
# needed (mdib_neg_int_remember_1b)
#
# Sequence C: Start with the internal item with a moderate cross-loading 
# (mdib_neg_int_email_6b), then remove the external item that loaded with the 
# internal factor (mdib_neg_ext_server_2a), and then remove the nonsalient item 
# if still needed (mdib_neg_int_remember_1b)
#

removal_sequences <- list(
  ns_int_ext = c(
    "mdib_neg_int_remember_1b",
    "mdib_neg_int_email_6b",
    "mdib_neg_ext_server_2a"
  ),
  ext_first = c(
    "mdib_neg_ext_server_2a",
    "mdib_neg_int_email_6b",
    "mdib_neg_int_remember_1b"
  ),
  int_first = c(
    "mdib_neg_int_email_6b",
    "mdib_neg_ext_server_2a",
    "mdib_neg_int_remember_1b"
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

# ---------------------------------------------------------------------------- #
# Step 9: Sensitivity analysis for additional sequence 
# ---------------------------------------------------------------------------- #

# Sequence D: Start with the item that did not load saliently on either factor,
# then remove the external item with a theory-inconsistent loading and the internal 
# item with a mild cross-loading.

removal_sequences <- list(
  focused = c(
    "mdib_neg_int_remember_1b",
    "mdib_neg_ext_server_2a",
    "mdib_neg_int_email_6b"
  )
)

removal_path <- file.path(efa_path, "rm_Seq_D")

for (sequence_name in names(removal_sequences)) {
  run_removal_sequence(
    df = mdib_bl_neg_12,
    sequence_name = sequence_name,
    removal_order = removal_sequences[[sequence_name]],
    base_path = removal_path
  )
}