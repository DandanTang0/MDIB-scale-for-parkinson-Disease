# Standalone bootstrap sensitivity analysis for categorical omega.
# Run from the project root after Script 4b. This script loads its own data
# and writes separate aggregate results without requiring Script 5.
source("code/1a_define_functions.R")
groundhog_day <- version_control()
groundhog.library(c("lavaan", "semTools", "MBESS", "boot"), groundhog_day)

load("data/further_clean/mdib_bl_neg_12_ord_pd.RData")
scales <- list(
  internal = c("mdib_neg_int_cleaning_4c", "mdib_neg_int_email_6b",
               "mdib_neg_int_medication_8b", "mdib_neg_int_cough_12b"),
  external = c("mdib_neg_ext_reminder_3c", "mdib_neg_ext_neighbor_5a",
               "mdib_neg_ext_exercise_7a", "mdib_neg_ext_walk_9c",
               "mdib_neg_ext_job_10a", "mdib_neg_ext_stumble_11c")
)
stopifnot(nrow(mdib_bl_neg_12_ord) == 82L, !anyNA(mdib_bl_neg_12_ord),
          all(vapply(mdib_bl_neg_12_ord, is.ordered, logical(1))))

# MBESS discards the fitted CFA when it returns omega. Record its post-fit
# check on the same fit, using a local copy of the pinned statistic. Leave
# the installed namespace and all numerator/denominator calculations intact.
stopifnot(as.character(packageVersion("MBESS")) == "4.9.41")
statistic <- getFromNamespace(".catOmega", "MBESS")
steps <- as.list(body(statistic))
stopifnot(identical(tail(steps, 1)[[1]], quote(reliab)),
          any(vapply(steps, function(x) identical(x, quote(reliab <- NA)), logical(1))))
steps[[length(steps)]] <- quote({
  passed <- converged && isTRUE(lavaan::lavInspect(fit, "post.check"))
  c(omega = reliab, converged = converged, passed = passed)
})
body(statistic) <- as.call(steps)

resample <- function(data, indices) {
  # A failed calculation has no finite omega. MBESS prints a matrix per draw.
  tryCatch({
    invisible(capture.output(value <- suppressWarnings(statistic(data[indices, , drop = FALSE]))))
    value
  }, error = function(e) {
    c(omega = NA_real_, converged = 0, passed = 0)
  })
}

percentile_ci <- function(draws, keep) {
  draws$t[!keep, 1] <- NA_real_
  boot::boot.ci(draws, type = "perc", conf = .95, index = 1)$percent[4:5]
}

check_score <- function(domain) {
  items <- scales[[domain]]
  data <- mdib_bl_neg_12_ord[, items, drop = FALSE]
  model <- paste("f1 =~", paste(items, collapse = " + "))
  fit <- lavaan::cfa(model, data = mdib_bl_neg_12_ord, std.lv = TRUE,
                     ordered = TRUE, estimator = "WLSMV")
  stopifnot(lavaan::lavInspect(fit, "converged"), lavaan::lavInspect(fit, "post.check"))
  implied <- semTools::compRelSEM(fit, obs.var = FALSE, ord.scale = TRUE)
  observed <- semTools::compRelSEM(fit, obs.var = TRUE, ord.scale = TRUE)

  # This separate sensitivity analysis resets the seed for each score.
  # Script 5 uses a single seed for the primary series of four intervals.
  set.seed(1234)
  draws <- boot::boot(data, resample, R = 1000)
  omega <- draws$t[, 1]
  finite <- is.finite(omega)
  converged <- draws$t[, 2] == 1
  passed <- draws$t[, 3] == 1
  in_range <- finite & omega >= 0 & omega <= 1
  eligible <- converged & passed & in_range
  stopifnot(abs(observed - draws$t0[1]) < 1e-6, draws$t0[3] == 1)
  unfiltered <- percentile_ci(draws, finite)
  filtered <- percentile_ci(draws, eligible)
  data.frame(
    domain = domain, model_implied = unname(implied), observed = unname(observed),
    MBESS = unname(draws$t0[1]), draws = draws$R, finite = sum(finite),
    nonconverged_or_error = sum(!converged),
    post_check_failed = sum(converged & !passed),
    out_of_range = sum(finite & !in_range), retained = sum(eligible),
    unfiltered_lower = unfiltered[1], unfiltered_upper = unfiltered[2],
    filtered_lower = filtered[1], filtered_upper = filtered[2],
    max_endpoint_change = max(abs(filtered - unfiltered))
  )
}

results <- do.call(rbind, lapply(names(scales), check_score))
out <- "results/internal_consistency"
dir.create(out, recursive = TRUE, showWarnings = FALSE)
write.csv(results, file.path(out, "categorical_omega_sensitivity.csv"), row.names = FALSE)
writeLines(capture.output(sessionInfo()), file.path(out, "sensitivity_session.txt"))
print(results)
