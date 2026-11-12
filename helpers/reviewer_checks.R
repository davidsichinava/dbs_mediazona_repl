# Helpers for the data annex. Models and sample decisions are in analysis.R.
# No names, dates of birth, source links or record identifiers are written to tables.
stopifnot(requireNamespace("MASS", quietly = TRUE), requireNamespace("ordinal", quietly = TRUE),
          requireNamespace("fixest", quietly = TRUE))

annex_prepare_data <- function(data) {
  data |>
    mutate(
      annex_row = seq_len(nrow(data)),
      rank_large_f = rank_large_factor(match(rank_large_f, rank_large_levels()) - 1L),
      age_group2 = factor(age_group2, levels = c("<30", "30-39", "40+", "Missing")),
      agr_ethnos = relevel(factor(agr_ethnos), ref = "BelRusUkr"),
      force_type = relevel(factor(force_type), ref = "Army"),
      region = na_if(region, ""),
      death_year = factor(if_else(is.na(lubridate::dmy(death, quiet = TRUE)),
                                 "Unknown", as.character(lubridate::year(lubridate::dmy(death, quiet = TRUE))))),
      ordinal_missing = as.integer(is.na(rank_large_f)),
      source_rank_missing = as.integer(rank_missing_source),
      senior = if_else(is.na(rank_large_f), NA_integer_, as.integer(rank_large_f %in% rank_large_levels()[4:5])),
      name_group = case_when(agr_ethnos == "BelRusUkr" ~ "Eastern Slavic",
                            !is.na(agr_ethnos) & agr_ethnos != "INVALID" ~ "NESE", TRUE ~ NA_character_),
      # INVALID is a failed assignment, not a minority identity or a valid score.
      nese_bessudnov = if_else(is.na(agr_ethnos) | agr_ethnos == "INVALID", NA_real_, nese_bessudnov)
    )
}

annex_common_sample <- function(data, outcome = "officer", include_unreliable = FALSE) {
  variables <- c(outcome, "nese_bessudnov", "agr_ethnos", "age_group2", "force_type",
                 "region", "millionaires", "quintile", "ethn_category", "national_republics")
  data <- data[complete.cases(data[, variables]), ]
  if (!include_unreliable) data <- filter(data, !agr_ethnos %in% c("Jewish", "Yakut"))
  droplevels(data)
}

annex_compact_fit <- function(fit) {
  # data.save is sufficient for later diagnostics. Do not serialize the calling
  # environment, which can recursively capture the other fits and source data.
  fit$data <- fit$data[, intersect(c(all.vars(formula(fit)), "region"), names(fit$data)), drop = FALSE]
  fit$call_env <- NULL
  if (inherits(fit$fml, "formula")) environment(fit$fml) <- baseenv()
  for (name in names(fit$fml_all)) {
    if (inherits(fit$fml_all[[name]], "formula")) environment(fit$fml_all[[name]]) <- baseenv()
  }
  fit
}

annex_fit <- function(formula, data, id, description, directory) {
  cat("Fitting", id, "N =", nrow(data), "\n"); flush.console()
  warnings <- character()
  fit <- withCallingHandlers(
    fixest::feols(formula, data = data, vcov = ~ region, fixef.rm = "none", notes = FALSE, data.save = TRUE),
    warning = function(w) {warnings <<- c(warnings, conditionMessage(w)); invokeRestart("muffleWarning")}
  )
  fit$annex <- list(id = id, description = description, warnings = unique(warnings),
                    n_input = nrow(data), clusters = n_distinct(data$region),
                    row_ids = as.integer(data$annex_row))
  fit <- annex_compact_fit(fit)
  saveRDS(fit, file.path(directory, paste0(id, ".rds")))
  fit
}

annex_coefs <- function(model) {
  if (inherits(model, "fixest")) {
    co <- fixest::coeftable(model)
    degrees <- fixest::degrees_freedom(model, type = "t")
    critical <- qt(.975, degrees)
    tibble(term = rownames(co), estimate = co[, 1], std_error = co[, 2],
           p_value = co[, 4], conf_low = co[, 1] - critical * co[, 2],
           conf_high = co[, 1] + critical * co[, 2], status = "OK", df = degrees)
  } else extract_table_4_coefficients(model)
}

annex_lpm_diagnostics <- function(model) {
  estimates <- fitted(model)
  tibble(N = nobs(model), clusters = model$annex$clusters,
         inference_df = fixest::degrees_freedom(model, type = "t"),
         R_squared = unname(fixest::r2(model, "r2")),
         outcome_mean = mean(fixest::fixest_data(model, sample = "estimation")[[all.vars(formula(model))[1]]]),
         prediction_below_zero = sum(estimates < 0), prediction_above_one = sum(estimates > 1),
         excluded_in_fit = model$annex$n_input - nobs(model),
         omitted_collinear = paste(model$collin.var, collapse = "; "),
         warnings = paste(model$annex$warnings, collapse = "; "), model = model$annex$id)
}

annex_wilson <- function(events, N) {
  z <- qnorm(.975); prop <- events/N
  center <- (prop + z^2/(2*N))/(1 + z^2/N)
  half <- z * sqrt(prop*(1-prop)/N + z^2/(4*N^2))/(1+z^2/N)
  tibble(proportion = prop, lower = center-half, upper = center+half)
}

annex_missing_descriptives <- function(data, variable) {
  data |>
    group_by(across(all_of(variable)), .drop = FALSE) |>
    summarise(N = n(), source_missing = sum(source_rank_missing), ordinal_missing = sum(ordinal_missing),
              officer_known = sum(!is.na(officer)), missing_memorial = sum(is.na(ethn_non_e_slavs)), .groups = "drop") |>
    mutate(across(c(source_missing, ordinal_missing, missing_memorial), ~100*.x/N, .names = "{.col}_pct"))
}

annex_strict_match <- function(data, path) {
  # Require full valid dates and one source record on each side of each key.
  # Do not deduplicate people into artificially unique keys.
  full_dob <- function(x) {
    x <- trimws(as.character(x))
    valid <- grepl("^[0-9]{2}\\.[0-9]{2}\\.[0-9]{4}$", x)
    parsed <- suppressWarnings(as.Date(ifelse(valid, x, NA_character_), "%d.%m.%Y"))
    parsed[!is.na(parsed) & format(parsed, "%d.%m.%Y") != x] <- NA
    parsed
  }
  mediazona <- mutate(data, dob = full_dob(birth))
  leak <- read_csv(path, show_col_types = FALSE)
  leak <- mutate(leak, dob = as.Date(dob))
  mediazona_keys <- filter(mediazona, !is.na(dob), !is.na(name), name != "") |> count(name, dob, name = "n_mz")
  leak_keys <- filter(leak, !is.na(dob), !is.na(name), name != "") |> count(name, dob, name = "n_leak")
  overlapping <- inner_join(mediazona_keys, leak_keys, by = c("name", "dob"), na_matches = "never")
  keys <- filter(overlapping, n_mz == 1, n_leak == 1) |> select(name, dob)
  matched <- semi_join(mediazona, keys, by = c("name", "dob"), na_matches = "never")
  flow <- tibble(stage = c("Mediazona records", "Mediazona valid name and full DOB", "Leak records",
                           "Leak valid name and DOB", "Overlapping keys before uniqueness restriction",
                           "Overlapping ambiguous keys excluded", "Unique one to one matched records",
                           "Matched records with binary officer status", "Matched records with ordinal rank"),
                 N = c(nrow(data), sum(!is.na(mediazona$dob) & !is.na(mediazona$name) & mediazona$name != ""),
                       nrow(leak), sum(!is.na(leak$dob) & !is.na(leak$name) & leak$name != ""),
                       nrow(overlapping), sum(overlapping$n_mz > 1 | overlapping$n_leak > 1),
                       nrow(matched), sum(!is.na(matched$officer)), sum(!is.na(matched$rank_large_f))))
  list(data = matched, flow = flow)
}

annex_ordered_diagnostics <- function(model, id) {
  variance <- vcov(model)
  hessian <- model$Hessian
  eigenvalues <- if (!is.null(hessian)) eigen(hessian, symmetric = TRUE, only.values = TRUE)$values else NA_real_
  tibble(N = nobs(model), AIC = AIC(model), logLik = as.numeric(logLik(model)),
         convergence = if (!is.null(model$convergence)) model$convergence else model$optRes$convergence,
         hessian_condition = if (all(is.finite(eigenvalues))) max(eigenvalues)/min(eigenvalues) else NA_real_,
         minimum_eigenvalue = min(eigenvalues),
         maximum_gradient = if (!is.null(model$gradient)) max(abs(model$gradient)) else NA_real_,
         unstable_slopes = sum(annex_coefs(model)$status != "OK"),
         covariance_finite = all(is.finite(variance)), model = id)
}

annex_ordered_contrast <- function(model, variable, from, to) {
  # P(junior officer or above) equals the upper tail above the warrant threshold.
  data <- model.frame(model)
  d0 <- d1 <- data
  if (is.factor(data[[variable]])) {
    d0[[variable]] <- factor(from, levels = levels(data[[variable]]))
    d1[[variable]] <- factor(to, levels = levels(data[[variable]]))
  } else {d0[[variable]] <- from; d1[[variable]] <- to}
  design <- function(d) model.matrix(delete.response(terms(model)), d, contrasts.arg = model$contrasts)[, names(coef(model)), drop = FALSE]
  x0 <- design(d0); x1 <- design(d1); b <- coef(model)
  # Dropped or unused terms do not identify a contrast; do not report zero effects.
  if (isTRUE(all.equal(x0, x1, check.attributes = FALSE))) return(tibble())
  threshold <- match("Junior officers", levels(model.response(data))) - 1L
  stopifnot(!is.na(threshold), threshold > 0L, threshold <= length(model$zeta))
  p0 <- plogis(drop(x0 %*% b) - model$zeta[threshold]); p1 <- plogis(drop(x1 %*% b) - model$zeta[threshold])
  gradient <- c(colMeans(x1 * (p1*(1-p1))) - colMeans(x0 * (p0*(1-p0))), rep(0, length(model$zeta)))
  names(gradient) <- c(names(b), names(model$zeta))
  gradient[names(model$zeta)[threshold]] <- mean(p0*(1-p0) - p1*(1-p1))
  variance <- vcov(model)[names(gradient), names(gradient)]
  se <- sqrt(as.numeric(t(gradient) %*% variance %*% gradient))
  unstable <- any(annex_coefs(model)$status != "OK")
  tibble(variable = variable, contrast = paste(from, "to", to), estimate = mean(p1-p0),
         std_error = if (unstable) NA_real_ else se,
         conf_low = if (unstable) NA_real_ else mean(p1-p0)-1.96*se,
         conf_high = if (unstable) NA_real_ else mean(p1-p0)+1.96*se,
         status = if (unstable) "Interval withheld due to unstable fit" else "Model based delta interval")
}
