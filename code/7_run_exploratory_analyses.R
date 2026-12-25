# ---------------------------------------------------------------------------- #
# Run Exploratory Analyses
# Original code by: Jeremy W. Eberle
# Minor modifications by: Dandan Tang
# ---------------------------------------------------------------------------- #

# ---------------------------------------------------------------------------- #
# Notes ----
# ---------------------------------------------------------------------------- #

# Before running this script, restart R and set the working directory to the
# project root. Run Script 6 first to generate the wide PD data.

# ---------------------------------------------------------------------------- #
# Check correct R version and load packages ----
# ---------------------------------------------------------------------------- #

# Load custom functions

source("./code/1a_define_functions.R")

# Check correct R version, load groundhog package, and specify groundhog_day

groundhog_day <- version_control()

# No packages loaded

# Set seed

set.seed(1234)

# ---------------------------------------------------------------------------- #
# Import data ----
# ---------------------------------------------------------------------------- #

load("./data/further_clean/mdib_pd_dat_short_wide.RData")
stopifnot(exists("mdib_pd_dat_short_wide"))
stopifnot(nrow(mdib_pd_dat_short_wide) == 82)
stopifnot(all(c("neuroqol_anx_m.baseline", "neuroqol_anx_m.followup",
                "mdib_neg_10_int_m.baseline", "mdib_neg_10_ext_m.baseline") %in%
              names(mdib_pd_dat_short_wide)))

descriptives_path <- "./results/descriptives/"
dir.create(descriptives_path, recursive = TRUE, showWarnings = FALSE)

# ---------------------------------------------------------------------------- #
# Inspect distribution of Neuro-QoL Anxiety ----
# ---------------------------------------------------------------------------- #

pdf(file.path(descriptives_path, "neuroqol_anx_hists.pdf"))
hist(mdib_pd_dat_short_wide$neuroqol_anx_m.baseline,
     main = "Neuro-QoL Anxiety: baseline", xlab = "Mean item score")
hist(mdib_pd_dat_short_wide$neuroqol_anx_m.followup,
     main = "Neuro-QoL Anxiety: follow-up", xlab = "Mean item score")
dev.off()

# ---------------------------------------------------------------------------- #
# Compute NeuroQoL-Anxiety total score ----
# ---------------------------------------------------------------------------- #

# Multiply the mean of available items by 8 to obtain the raw total score.
# If item responses are missing, the total is prorated rather than observed.

mdib_pd_dat_short_wide$neuroqol_anx_tot.baseline <- mdib_pd_dat_short_wide$neuroqol_anx_m.baseline * 8
mdib_pd_dat_short_wide$neuroqol_anx_tot.followup <- mdib_pd_dat_short_wide$neuroqol_anx_m.followup * 8


x <- as.numeric(as.matrix(mdib_pd_dat_short_wide$neuroqol_anx_tot.baseline))
mean_all <- mean(x, na.rm = TRUE)
sd_all   <- sd(x, na.rm = TRUE)

mean_all
sd_all


# ---------------------------------------------------------------------------- #
# Compute selected descriptives ----
# ---------------------------------------------------------------------------- #

# Define function for computing sample size, summary, and standard deviation

compute_desc <- function(df, var) {
  n <- sum(!is.na(df[, var]))
  summary <- round(summary(df[, var]), 2)
  sd <- format(round(sd(df[, var], na.rm = TRUE), 2),
               nsmall = 2, trim = TRUE)
  
  cat("Variable:", var, "\n\n")
  
  cat("Summary: ", "\n")
  print(summary)
  cat("\n")
  
  cat("SD =", sd, "\n")
  cat("n =", n, "\n\n")
}

# Run function and export results

sink(file = file.path(descriptives_path, "descriptives.txt"))
compute_desc(mdib_pd_dat_short_wide, "neuroqol_anx_m.baseline")
compute_desc(mdib_pd_dat_short_wide, "neuroqol_anx_tot.baseline")
compute_desc(mdib_pd_dat_short_wide, "mdib_neg_10_int_m.baseline")
compute_desc(mdib_pd_dat_short_wide, "mdib_neg_10_ext_m.baseline")
sink()

