# BovineSim 31.13.12 — application interface/help review, 11 November 2026.
# Scientific and demographic simulation core is unchanged relative to the
# 11-November Compare strategies + Replicate_Results version.
# Changes: Scenario section 04, documentation, inventory-date confirmation removal,
# and app-build provenance. Compare strategies replicate export and plot retained.
# Optional: install.packages("ggrepel") for non-overlapping automatic chart labels.


# =====================================================================

# -----------------------------
# 0) Dependency checks (no automatic installation)
# -----------------------------
# Upload limit is configurable for local/Posit deployment. A conservative 1 GB
# default avoids granting every session an unconditional 2 GB request budget,
# while administrators can raise it up to the hard 2 GB ceiling when justified.
.bovine_upload_env <- suppressWarnings(as.numeric(Sys.getenv("BOVINE_MAX_UPLOAD_MB", unset = "")))
.bovine_upload_opt <- suppressWarnings(as.numeric(getOption("bovineSim.max_upload_mb", NA_real_)))
BOVINE_MAX_UPLOAD_MB <- if (is.finite(.bovine_upload_opt) && .bovine_upload_opt > 0) {
  .bovine_upload_opt
} else if (is.finite(.bovine_upload_env) && .bovine_upload_env > 0) {
  .bovine_upload_env
} else {
  1024
}
BOVINE_MAX_UPLOAD_MB <- max(1, min(2048, BOVINE_MAX_UPLOAD_MB))
options(shiny.maxRequestSize = BOVINE_MAX_UPLOAD_MB * 1024^2)
rm(.bovine_upload_env, .bovine_upload_opt)

required_packages <- c(
  "shiny", "shinydashboard", "readxl", "readr", "dplyr", "tidyr",
  "ggplot2", "DT", "stringr", "openxlsx", "data.table", "tibble", "scales"
)

check_required_packages <- function(pkgs) {
  missing_pkgs <- pkgs[!vapply(pkgs, requireNamespace, quietly = TRUE, FUN.VALUE = logical(1))]
  if (length(missing_pkgs) > 0L) {
    stop(
      paste0(
        "Missing R packages: ", paste(missing_pkgs, collapse = ", "), ".\n",
        "For reproducible analyses, the application does not install dependencies automatically. ",
        "For a validated production/research release, restore the project renv.lock created from the validated R environment."
      ),
      call. = FALSE
    )
  }
  invisible(TRUE)
}
check_required_packages(required_packages)

suppressPackageStartupMessages({
  library(shiny)
  library(shinydashboard)
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(DT)
  library(stringr)
  library(openxlsx)
  library(data.table)
})

# Utiliser le moteur multithread déjà fourni par data.table. Aucun compilateur,
# Rtools ou package système supplémentaire n'est nécessaire.
BOVINE_DT_THREADS <- tryCatch({
  physical <- parallel::detectCores(logical = FALSE)
  if (!is.finite(physical) || physical < 1L) physical <- parallel::detectCores(logical = TRUE)
  if (!is.finite(physical) || physical < 1L) physical <- 1L
  physical <- as.integer(physical)

  # On a multi-user Posit server, letting every R worker consume all CPU cores
  # causes severe oversubscription. Administrators can override this with the
  # BOVINE_DT_THREADS environment variable or bovineSim.dt_threads option.
  env_threads <- suppressWarnings(as.integer(Sys.getenv("BOVINE_DT_THREADS", unset = "")))
  option_threads <- suppressWarnings(as.integer(getOption("bovineSim.dt_threads", NA_integer_)))
  configured <- if (is.finite(option_threads) && option_threads >= 1L) {
    option_threads
  } else if (is.finite(env_threads) && env_threads >= 1L) {
    env_threads
  } else {
    min(4L, max(1L, physical - 1L))
  }
  target <- max(1L, min(as.integer(configured), physical))
  data.table::setDTthreads(target)
  target
}, error = function(e) {
  data.table::getDTthreads()
})
BOVINE_ENGINE_VERSION <- "31.13.12-infection-preserving-turnover-experimental"
BOVINE_APPLICATION_BUILD <- "2026-11-11-prepublication-ui-help-review"

# Parallel Monte Carlo repetitions. On Posit/Linux, forked workers inherit the
# large read-only prepared_static object using copy-on-write, avoiding the full
# serialization/copy cost of a PSOCK cluster. The administrator can cap the
# number of workers with BOVINE_REP_WORKERS_LIMIT. The UI may request fewer.
bovine_detect_physical_cores <- function() {
  x <- suppressWarnings(parallel::detectCores(logical = FALSE))
  if (!is.finite(x) || x < 1L) x <- suppressWarnings(parallel::detectCores(logical = TRUE))
  if (!is.finite(x) || x < 1L) x <- 1L
  as.integer(x)
}

BOVINE_PHYSICAL_CORES <- bovine_detect_physical_cores()
BOVINE_REP_WORKERS_LIMIT <- {
  env_limit <- suppressWarnings(as.integer(Sys.getenv("BOVINE_REP_WORKERS_LIMIT", unset = "")))
  option_limit <- suppressWarnings(as.integer(getOption("bovineSim.rep_workers_limit", NA_integer_)))
  configured <- if (is.finite(option_limit) && option_limit >= 1L) {
    option_limit
  } else if (is.finite(env_limit) && env_limit >= 1L) {
    env_limit
  } else {
    min(4L, BOVINE_PHYSICAL_CORES)
  }
  if (.Platform$OS.type == "windows") 1L else max(1L, min(as.integer(configured), BOVINE_PHYSICAL_CORES))
}

BOVINE_REP_WORKERS_DEFAULT <- {
  env_workers <- suppressWarnings(as.integer(Sys.getenv("BOVINE_REP_WORKERS", unset = "")))
  option_workers <- suppressWarnings(as.integer(getOption("bovineSim.rep_workers", NA_integer_)))
  configured <- if (is.finite(option_workers) && option_workers >= 1L) {
    option_workers
  } else if (is.finite(env_workers) && env_workers >= 1L) {
    env_workers
  } else {
    min(2L, BOVINE_REP_WORKERS_LIMIT)
  }
  max(1L, min(as.integer(configured), BOVINE_REP_WORKERS_LIMIT))
}

bovine_resolve_rep_workers <- function(params, n_rep = NULL) {
  requested <- suppressWarnings(as.integer(params$rep_workers %||% BOVINE_REP_WORKERS_DEFAULT))
  if (!is.finite(requested) || requested < 1L) requested <- 1L
  requested <- min(requested, BOVINE_REP_WORKERS_LIMIT)
  if (.Platform$OS.type == "windows") return(1L)
  reps <- suppressWarnings(as.integer(n_rep %||% params$n_rep %||% 1L))
  min_reps <- suppressWarnings(as.integer(getOption("bovineSim.parallel_min_reps", 200L)))
  if (!is.finite(min_reps) || min_reps < 1L) min_reps <- 200L
  if (!is.finite(reps) || reps < min_reps) return(1L)
  max(1L, requested)
}

message(
  "Engine v", BOVINE_ENGINE_VERSION,
  " active — experimental demographic revision B: strictly positive within-herd prevalence + repetition-specific historical-year bootstrap + strict inventory dates + 30-year horizon; fast summary/slaughter paths retained (computational checks do not imply external biological validation); data.table threads: ",
  BOVINE_DT_THREADS, "; repetition workers default/max: ",
  BOVINE_REP_WORKERS_DEFAULT, "/", BOVINE_REP_WORKERS_LIMIT
)

# -----------------------------
# 1) Fonctions utilitaires
# -----------------------------

clip01 <- function(x) pmin(pmax(x, 0), 1)

# Central validation used by both the main simulation and optimization engine.
# The UI has the same limits, but engine-level guards prevent direct/internal
# calls from bypassing them.
validate_simulation_dimensions <- function(n_rep, n_years) {
  r <- suppressWarnings(as.numeric(n_rep))
  y <- suppressWarnings(as.numeric(n_years))
  if (length(r) != 1L || !is.finite(r) || r < 1 || r != floor(r)) {
    stop("Number of repetitions must be an integer >= 1.", call. = FALSE)
  }
  if (r > 10000) {
    stop("Number of repetitions must be <= 10,000.", call. = FALSE)
  }
  if (length(y) != 1L || !is.finite(y) || y < 1 || y != floor(y)) {
    stop("Number of simulated years must be an integer >= 1.", call. = FALSE)
  }
  if (y > 30) {
    stop("Number of simulated years must be <= 30.", call. = FALSE)
  }
  invisible(list(n_rep = as.integer(r), n_years = as.integer(y)))
}

# Spreadsheet applications can interpret text beginning with =, +, - or @ as
# formulas. Scientific objects in memory are never changed; only exported text
# copies are neutralised by prefixing a single quote.
bovine_sanitize_spreadsheet_text <- function(x) {
  x <- as.character(x)
  risky <- !is.na(x) & grepl("^[[:space:]]*[=+@-]", x, perl = TRUE)
  x[risky] <- paste0("'", x[risky])
  x
}

bovine_sanitize_spreadsheet_data <- function(x) {
  if (is.data.frame(x)) {
    out <- x
    for (nm in names(out)) {
      if (is.character(out[[nm]]) || is.factor(out[[nm]])) {
        out[[nm]] <- bovine_sanitize_spreadsheet_text(out[[nm]])
      }
    }
    return(out)
  }
  if (is.matrix(x) && (is.character(x) || is.factor(x))) {
    out <- x
    out[] <- bovine_sanitize_spreadsheet_text(out)
    return(out)
  }
  if (is.character(x) || is.factor(x)) return(bovine_sanitize_spreadsheet_text(x))
  x
}

bovine_write_data <- function(wb, sheet, x, ...) {
  openxlsx::writeData(wb, sheet, bovine_sanitize_spreadsheet_data(x), ...)
}


# ==============================================================
# Presentation-only exports (method B, calculation engine unchanged)
# ==============================================================
# These functions only read completed sim_results(). They do not
# change epidemiological, demographic or stochastic model state.

bovine_export_summary_specs <- function(group) {
  specs <- switch(group,
    epidemiology = c(
      'nb_herds' = 'Active herds',
      'total_population_animals' = 'Cattle in active population',
      'nb_infected_herds_all' = 'Infected herds',
      'total_positive_anim' = 'Infected cattle',
      'nb_new_positive_herds_import' = 'New infected herds through movement',
      'transported_infected_anim' = 'Infected cattle moved',
      'infected_destination_swap_anim' = 'Compensating swaps at fully infected destinations',
      'movement_source_refill_anim' = 'Positions refilled after movement'
    ),
    surveillance = c(
      'nb_herds_selected' = 'Herds selected',
      'nb_herds_tested' = 'Herds tested',
      'nb_bovins_age_eligible_test1' = 'Cattle eligible for primary testing in selected herds',
      'nb_bovins_test1' = 'Cattle tested (Test 1)',
      'nb_bovins_test2' = 'Cattle tested (Test 2)',
      'final_diag_TP_anim' = 'True-positive cattle, final diagnostic',
      'final_diag_FP_anim' = 'False-positive cattle, final diagnostic',
      'final_diag_TP_herd' = 'True-positive herds, final diagnostic',
      'final_diag_FP_herd' = 'False-positive herds, final diagnostic',
      'nb_bovins_abattoir' = 'Cattle examined at slaughterhouse',
      'slaughter_TP_anim' = 'True-positive slaughterhouse cattle',
      'slaughter_FP_anim' = 'False-positive slaughterhouse cattle',
      'bulk_milk_tested' = 'Bulk-milk samples tested',
      'bulk_milk_positive' = 'Positive bulk-milk samples'
    ),
    sensitivity = c(
      'nb_infected_herds_all' = 'Infected herds (denominator context)',
      'nb_infected_herds_tested' = 'Infected herds tested (denominator context)',
      'expected_detected_infected_herds' = 'Expected infected herds detected',
      'herd_sensitivity_expected' = 'Conditional herd sensitivity, expected',
      'herd_sensitivity_realized' = 'Conditional herd sensitivity, simulated',
      'hse_scenario_program_expected' = 'Diagnostic programme herd sensitivity, expected',
      'hse_scenario_program_realized' = 'Diagnostic programme herd sensitivity, simulated',
      'hse_slaughter_program_expected' = 'Slaughterhouse programme herd sensitivity, expected',
      'hse_slaughter_program_realized' = 'Slaughterhouse programme herd sensitivity, simulated',
      'hse_whole_program_expected' = 'Whole-programme herd sensitivity, expected',
      'hse_whole_program_realized' = 'Whole-programme herd sensitivity, simulated'
    ),
    costs = c(
      'cost_total' = 'Total modelled cost',
      'cost_testing_total' = 'Testing costs',
      'cost_test1_total' = 'Primary testing cost',
      'cost_bulk_milk_total' = 'Bulk-milk testing cost',
      'cost_test2_total' = 'Follow-up testing cost',
      'cost_sampling_operations_total' = 'Sampling and veterinary visits cost',
      'cost_culling_total' = 'Culling costs',
      'cost_culling_slaughterhouse_total' = 'Slaughterhouse-triggered culling cost',
      'cost_culling_farm_total' = 'On-farm culling cost',
      'cost_culling_reactor_only_total' = 'Reactor-only culling cost',
      'cost_reconciliation_error' = 'Cost reconciliation discrepancy'
    ),
    stop('Unknown summary group: ', group, call. = FALSE)
  )
  data.frame(field = names(specs), label = unname(specs), stringsAsFactors = FALSE)
}

bovine_export_summary_metrics <- function(annual, group, currency_code = 'EUR') {
  stopifnot(is.data.frame(annual), all(c('period', 'stage') %in% names(annual)))
  annual <- annual[as.character(annual$stage) == 'end', , drop = FALSE]
  if (!nrow(annual)) stop('No completed annual rows to export.', call. = FALSE)
  yrs <- sort(unique(as.integer(annual$period)))
  years_idx <- lapply(yrs, function(yr) which(as.integer(annual$period) == yr))
  specs <- bovine_export_summary_specs(group)
  specs <- specs[specs$field %in% names(annual), , drop = FALSE]
  if (!nrow(specs)) stop('No columns available for summary group ', group, call. = FALSE)
  percent_fields <- grep('(^hse_|^herd_sensitivity_)', specs$field, value = TRUE)
  rows <- vector('list', length(yrs) * nrow(specs))
  k <- 0L
  for (j in seq_len(nrow(specs))) {
    nm <- specs$field[j]
    values <- suppressWarnings(as.numeric(annual[[nm]]))
    for (i in seq_along(yrs)) {
      v <- values[years_idx[[i]]]
      v <- v[is.finite(v)]
      q <- if (length(v)) stats::quantile(v, probs = c(.25, .5, .75), names = FALSE, na.rm = TRUE, type = 7) else rep(NA_real_, 3L)
      k <- k + 1L
      rows[[k]] <- data.frame(
        year = yrs[i], indicator = specs$label[j], source_field = nm,
        unit = if (nm %in% percent_fields) 'proportion (0-1)' else if (group == 'costs') currency_code else 'count / months as named',
        mean = if (length(v)) mean(v) else NA_real_,
        median = q[2L], p25 = q[1L], p75 = q[3L], n_defined = length(v),
        stringsAsFactors = FALSE
      )
    }
  }
  do.call(rbind, rows[seq_len(k)])
}

bovine_export_summary_timing <- function(profile) {
  empty <- data.frame(phase = character(), timing_level = character(),
                      n_observations = integer(), total_seconds = numeric(),
                      mean_seconds = numeric(), p95_seconds = numeric())
  if (is.null(profile) || !is.data.frame(profile) || !nrow(profile) ||
      !all(c('phase', 'timing_level', 'elapsed_seconds') %in% names(profile))) return(empty)
  # 'total' rows include internal detail phases and MUST NOT be added again.
  d <- profile[as.character(profile$timing_level) %in% c('detail', 'global'), , drop = FALSE]
  d <- d[is.finite(suppressWarnings(as.numeric(d$elapsed_seconds))), , drop = FALSE]
  if (!nrow(d)) return(empty)
  key <- unique(data.frame(phase = as.character(d$phase), timing_level = as.character(d$timing_level), stringsAsFactors = FALSE))
  out <- lapply(seq_len(nrow(key)), function(i) {
    ix <- as.character(d$phase) == key$phase[i] & as.character(d$timing_level) == key$timing_level[i]
    v <- as.numeric(d$elapsed_seconds[ix]); v <- v[is.finite(v)]
    data.frame(phase = key$phase[i], timing_level = key$timing_level[i],
               n_observations = length(v), total_seconds = sum(v),
               mean_seconds = mean(v), p95_seconds = as.numeric(stats::quantile(v, .95, names = FALSE)))
  })
  ans <- do.call(rbind, out)
  ans[order(-ans$total_seconds), , drop = FALSE]
}

bovine_export_summary_checks <- function(res) {
  result <- list()
  if (!is.null(res$internal_checks) && is.data.frame(res$internal_checks)) {
    z <- res$internal_checks
    if (all(c('controle', 'n_ecarts', 'ok') %in% names(z))) {
      result[[length(result)+1L]] <- data.frame(
        category = 'Internal identity', indicator = as.character(z$controle),
        value = as.character(z$n_ecarts), status = ifelse(is.na(z$ok), 'UNKNOWN', ifelse(as.logical(z$ok), 'OK', 'FAIL')),
        stringsAsFactors = FALSE)
    }
  }
  for (nm in c('check_summary', 'slaughter_input_check', 'movement_input_check', 'dairy_input_check')) {
    z <- res[[nm]]
    if (!is.data.frame(z) || !nrow(z)) next
    keep <- which(vapply(z, function(v) (is.atomic(v) || is.factor(v)) && length(v), logical(1)))
    if (!length(keep)) next
    result[[length(result)+1L]] <- data.frame(
      category = nm, indicator = names(z)[keep],
      value = vapply(z[1L, keep, drop = FALSE], function(v) paste(as.character(v), collapse = ','), character(1)),
      status = if (nm == 'check_summary') {
        vapply(z[1L, keep, drop = FALSE], function(v) {
          q <- suppressWarnings(as.numeric(v))
          if (length(q) == 1L && is.finite(q) && q == 0) 'OK' else 'REVIEW'
        }, character(1))
      } else rep('INFORMATION / REVIEW INPUT COVERAGE', length(keep)),
      stringsAsFactors = FALSE)
  }
  if (!length(result)) return(data.frame(category = character(), indicator = character(), value = character(), status = character()))
  do.call(rbind, result)
}

bovine_export_summary_readme <- function(res) {
  annual <- res$annual_summaries
  a <- annual[as.character(annual$stage) == 'end', , drop = FALSE]
  out <- data.frame(item = c('Purpose', 'Data scope', 'Repetitions in annual table', 'Simulation years',
                             'Observations', 'Reporting convention', 'Sensitivity convention',
                             'Timing convention', 'Archive', 'Confidentiality', 'Model version'),
                    value = c('Concise scientific report; not the full scientific archive',
                              'Completed model run',
                              as.character(length(unique(a$rep_id))),
                              as.character(length(unique(a$period))),
                              as.character(nrow(a)),
                              'Annual mean, median and interquartile range over repetitions',
                              'Mean of defined replicate-level sensitivity values; n_defined supplied',
                              'Only detail/global timings included; inclusive totals excluded to avoid double counting',
                              'Download the Complete scientific archive for raw per-repetition outputs',
                              'Do not distribute input identifiers or raw logs without review',
                              if (exists('BOVINE_ENGINE_VERSION', inherits = TRUE)) as.character(get('BOVINE_ENGINE_VERSION', inherits=TRUE)) else 'See Software sheet'),
                    stringsAsFactors = FALSE)
  meta <- res$execution_info
  if (is.data.frame(meta) && nrow(meta)) {
    out <- rbind(out, data.frame(item = paste0('execution.', names(meta)),
                                 value = vapply(meta[1L, , drop = FALSE], function(v) as.character(v[[1L]]), character(1)),
                                 stringsAsFactors = FALSE))
  }
  out
}

bovine_export_summary_sheet <- function(wb, sheet, df, key_cols = integer()) {
  openxlsx::addWorksheet(wb, sheet)
  if (is.null(df)) df <- data.frame(message = 'Not available in this scenario')
  if (!is.data.frame(df)) df <- as.data.frame(df, stringsAsFactors = FALSE)
  if (!ncol(df)) df <- data.frame(message = 'Not available in this scenario')
  bovine_write_data(wb, sheet, df, withFilter = nrow(df) > 0L)
  openxlsx::freezePane(wb, sheet, firstRow = TRUE)
  header <- openxlsx::createStyle(fgFill = '#193B59', fontColour = '#FFFFFF', textDecoration = 'bold')
  openxlsx::addStyle(wb, sheet, header, rows = 1, cols = seq_len(ncol(df)), gridExpand = TRUE, stack = TRUE)
  openxlsx::setColWidths(wb, sheet, cols = seq_len(ncol(df)), widths = 17)
  cols_long <- which(names(df) %in% c('item', 'indicator', 'source_field', 'phase', 'value'))
  if (length(cols_long)) openxlsx::setColWidths(wb, sheet, cols = cols_long, widths = 38)
  invisible(NULL)
}

bovine_export_summary_excel <- function(res, file, parameters_table, software_table) {
  stopifnot(is.list(res), is.data.frame(res$annual_summaries),
            is.character(file), length(file) == 1L)
  wb <- openxlsx::createWorkbook()
  code <- 'EUR'
  if (is.list(res$params) && !is.null(res$params$currency_code)) code <- as.character(res$params$currency_code)[1L]
  bovine_export_summary_sheet(wb, '01_README', bovine_export_summary_readme(res))
  bovine_export_summary_sheet(wb, '02_Epidemiology', bovine_export_summary_metrics(res$annual_summaries, 'epidemiology', code))
  bovine_export_summary_sheet(wb, '03_Surveillance', bovine_export_summary_metrics(res$annual_summaries, 'surveillance', code))
  bovine_export_summary_sheet(wb, '04_Sensitivity', bovine_export_summary_metrics(res$annual_summaries, 'sensitivity', code))
  bovine_export_summary_sheet(wb, '05_Demography', res$age_demography_annual)
  bovine_export_summary_sheet(wb, '06_Turnover', res$demographic_turnover)
  bovine_export_summary_sheet(wb, '07_Costs', bovine_export_summary_metrics(res$annual_summaries, 'costs', code))
  bovine_export_summary_sheet(wb, '08_Performance', bovine_export_summary_timing(res$timing_profile))
  bovine_export_summary_sheet(wb, '09_Controls', bovine_export_summary_checks(res))
  bovine_export_summary_sheet(wb, '10_Parameters', parameters_table)
  bovine_export_summary_sheet(wb, '11_Software', software_table)
  openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
  invisible(file)
}


# Keep the detailed technical error in server logs, but do not expose raw
# internal errors, paths or implementation details in the browser.
bovine_public_error_message <- function(e, context = "operation") {
  msg <- tryCatch(conditionMessage(e), error = function(...) "")
  message("BOVINE ERROR [", context, "]: ", msg)
  if (!nzchar(msg)) return("The operation failed. Check the inputs and try again.")
  internal <- grepl("^(Internal|Parallel repetition block|An aggregated internal check)", msg, ignore.case = TRUE)
  path_like <- grepl("([A-Za-z]:[/\\\\]|/home/|/mnt/|/tmp/)", msg, perl = TRUE)
  if (internal || path_like) {
    return("An internal calculation error occurred. No result was accepted. Please save the input settings and contact the application administrator with the server log timestamp.")
  }
  msg
}

parse_birth_dates_strict <- function(x) {
  txt <- as.character(x)
  exact_format <- !is.na(txt) & grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", txt)
  parsed <- data.table::as.IDate(rep(NA_character_, length(txt)), format = "%Y-%m-%d")
  if (any(exact_format)) {
    parsed[exact_format] <- data.table::as.IDate(txt[exact_format], format = "%Y-%m-%d")
  }
  invalid <- !exact_format | is.na(parsed)
  if (any(invalid)) {
    stop(
      paste0(
        "The inventory contains ", sum(invalid),
        " invalid or missing birth date(s). Required exact format: YYYY-MM-DD (e.g. 2019-04-23)."
      ),
      call. = FALSE
    )
  }
  parsed
}

# Binomiale conditionnelle à au moins un succès. Cette fonction est utilisée
# pour initialiser le nombre d'animaux infectés dans un troupeau déclaré infecté.
# La prévalence intra-troupeau doit être strictement positive dans tout troupeau
# infecté. prob == 0 est donc une erreur de scénario et n'est jamais corrigé
# silencieusement en un animal infecté.
rbinom_zero_truncated <- function(size, prob) {
  size <- pmax(0L, as.integer(size))
  prob <- as.numeric(prob)
  if (length(size) != length(prob)) {
    stop("Internal error: size and prob must have the same length for the zero-truncated binomial distribution.", call. = FALSE)
  }
  if (any(!is.finite(prob)) || any(prob < 0 | prob > 1)) {
    stop("Internal error: zero-truncated binomial probabilities must be finite and lie in [0, 1].", call. = FALSE)
  }

  out <- integer(length(size))
  impossible <- size <= 0L
  out[impossible] <- 0L

  valid <- !impossible
  if (!any(valid)) return(out)

  # A Binomial(size, 0) conditioned on >=1 success is mathematically undefined.
  # Scenario validation prevents this situation; this guard ensures direct engine
  # calls can never silently turn a zero prevalence into one infected animal.
  if (any(valid & prob <= 0)) {
    stop(
      "Within-herd prevalence must be strictly greater than 0 for an infected herd.",
      call. = FALSE
    )
  }

  idx_all <- valid & prob >= 1
  out[idx_all] <- size[idx_all]

  idx_mid <- valid & prob > 0 & prob < 1
  if (any(idx_mid)) {
    n_i <- size[idx_mid]
    p_i <- prob[idx_mid]
    log_p0 <- n_i * log1p(-p_i)
    p0 <- exp(log_p0)
    positive_mass <- -expm1(log_p0)

    # For an extremely small but strictly positive prevalence, finite-precision
    # conditioning may underflow. The conditional limiting distribution is then
    # concentrated on one success, so 1 is the numerically stable result.
    tiny <- positive_mass <= .Machine$double.eps
    draws <- integer(length(n_i))
    draws[tiny] <- 1L

    if (any(!tiny)) {
      u <- stats::runif(sum(!tiny))
      q <- stats::qbinom(
        p0[!tiny] + u * positive_mass[!tiny],
        size = n_i[!tiny],
        prob = p_i[!tiny]
      )
      draws[!tiny] <- pmax(1L, pmin(n_i[!tiny], as.integer(q)))
    }
    out[idx_mid] <- draws
  }
  out
}

empty_realized_performance_log <- function() {
  tibble::tibble(
    period = integer(0),
    rep_id = integer(0),
    component = character(0),
    age_class = character(0),
    sensitivity = numeric(0),
    specificity = numeric(0)
  )
}

# Tire des values dans [min, max] selon la distribution choisie.
# Options: fixe, uniforme, triangulaire, beta.
draw_parameter <- function(n, dist, min = NULL, max = NULL, mode = NULL, mean = NULL, sd = NULL, value = NULL, kappa = 40) {
  # Fonction unique utilisée par le moteur de simulation.
  # Elle garantit que la distribution sélectionnée dans l'interface est bien celle utilisée dans le calcul.
  n_num <- suppressWarnings(as.numeric(n))
  if (length(n_num) != 1L || !is.finite(n_num) || n_num < 0 || n_num != floor(n_num)) {
    stop("The number of draws must be an integer >= 0.", call. = FALSE)
  }
  n <- as.integer(n_num)

  if (is.null(dist) || length(dist) != 1L || is.na(dist)) {
    stop("Missing or invalid distribution.", call. = FALSE)
  }
  dist <- as.character(dist)

  if (dist == "fixe") {
    if (is.null(value) || length(value) != 1L || !is.finite(as.numeric(value))) {
      stop("Missing or invalid fixed value.", call. = FALSE)
    }
    return(rep(as.numeric(value), n))
  }

  # La normale positive n'utilise pas min/max. Elle doit donc être traitée
  # avant la validation des distributions bornées.
  if (dist == "normal_pos") {
    if (is.null(mean) || length(mean) != 1L || !is.finite(as.numeric(mean)) ||
        is.null(sd) || length(sd) != 1L || !is.finite(as.numeric(sd)) ||
        as.numeric(mean) < 0 || as.numeric(sd) < 0) {
      stop("Missing or invalid mean/SD for the normal distribution truncated at 0.", call. = FALSE)
    }
    mu <- as.numeric(mean)
    sigma <- as.numeric(sd)
    if (n == 0L) return(numeric(0))
    if (sigma == 0) return(rep(mu, n))

    # Normale tronquée à gauche en 0 par rejet des tirages négatifs.
    # Attention: mu est la moyenne de la normale AVANT troncature.
    out <- rnorm(n, mean = mu, sd = sigma)
    bad <- out < 0
    while (any(bad)) {
      out[bad] <- rnorm(sum(bad), mean = mu, sd = sigma)
      bad <- out < 0
    }
    return(out)
  }

  bounded_distributions <- c("uniforme", "triangulaire", "betapert", "beta")
  if (!(dist %in% bounded_distributions)) {
    stop(paste0("Unknown distribution: ", dist), call. = FALSE)
  }

  if (is.null(min) || length(min) != 1L || !is.finite(as.numeric(min)) ||
      is.null(max) || length(max) != 1L || !is.finite(as.numeric(max))) {
    stop("Invalid distribution parameters: min and max must be finite scalars.", call. = FALSE)
  }
  min <- as.numeric(min)
  max <- as.numeric(max)
  if (min > max) {
    stop("Invalid distribution parameters: min must be <= max.", call. = FALSE)
  }

  # Une distribution bornée dégénérée est une constante, quelle que soit sa famille.
  if (min == max) return(rep(min, n))

  if (dist == "uniforme") {
    return(runif(n, min = min, max = max))
  }

  if (dist == "triangulaire") {
    if (is.null(mode) || length(mode) != 1L || !is.finite(as.numeric(mode)) ||
        as.numeric(mode) < min || as.numeric(mode) > max) {
      stop("Missing mode or mode outside [min, max] for the triangular distribution.", call. = FALSE)
    }
    mode <- as.numeric(mode)
    u <- runif(n)
    c <- (mode - min) / (max - min)
    return(ifelse(
      u < c,
      min + sqrt(u * (max - min) * (mode - min)),
      max - sqrt((1 - u) * (max - min) * (max - mode))
    ))
  }

  if (dist == "betapert") {
    # BetaPERT classique: min, mode, max, avec lambda = 4.
    if (is.null(mode) || length(mode) != 1L || !is.finite(as.numeric(mode)) ||
        as.numeric(mode) < min || as.numeric(mode) > max) {
      stop("Missing mode or mode outside [min, max] for the BetaPERT distribution.", call. = FALSE)
    }
    mode <- as.numeric(mode)
    lambda <- 4
    alpha <- 1 + lambda * (mode - min) / (max - min)
    beta <- 1 + lambda * (max - mode) / (max - min)
    return(min + (max - min) * rbeta(n, shape1 = alpha, shape2 = beta))
  }

  # Beta bornée entre min et max, paramétrée par sa moyenne attendue.
  # Lorsque min < max, la moyenne doit être strictement intérieure aux bornes
  # afin de conserver des paramètres de forme strictement positifs.
  if (is.null(mean) || length(mean) != 1L || !is.finite(as.numeric(mean))) {
    stop("Missing or invalid mean for the Beta distribution.", call. = FALSE)
  }
  mean <- as.numeric(mean)
  if (mean <= min || mean >= max) {
    stop("For a non-degenerate Beta distribution, the mean must lie strictly between min and max.", call. = FALSE)
  }
  if (is.null(kappa) || length(kappa) != 1L || !is.finite(as.numeric(kappa)) ||
      as.numeric(kappa) < 2) {
    stop("The Beta concentration parameter kappa must be a finite scalar >= 2.", call. = FALSE)
  }
  kappa <- as.numeric(kappa)
  mu01 <- (mean - min) / (max - min)
  alpha <- mu01 * kappa
  beta <- (1 - mu01) * kappa
  min + (max - min) * rbeta(n, shape1 = alpha, shape2 = beta)
}

# Compatibilité avec les appels existants du modèle.
draw_distribution <- function(n, dist, min = NULL, max = NULL, central = NULL, kappa = 40) {
  # Une value déterministe est une distribution dégénérée : aucun tirage aléatoire
  # n'est effectué et la même value est utilisée partout où ce paramètre intervient.
  if (identical(dist, "fixe")) {
    return(draw_parameter(n, "fixe", value = central))
  }
  if (dist %in% c("triangulaire", "betapert")) {
    return(draw_parameter(n, dist, min = min, max = max, mode = central, kappa = kappa))
  }
  if (dist == "beta") {
    return(draw_parameter(n, dist, min = min, max = max, mean = central, kappa = kappa))
  }
  draw_parameter(n, dist, min = min, max = max, mode = central, mean = central, kappa = kappa)
}

draw_bovine_slaughter_cost <- function(n, params) {
  dist <- params$cost_bovine_slaughtered_dist %||% "fixe"
  if (dist == "fixe") {
    return(draw_parameter(n, "fixe", value = params$cost_bovine_slaughtered))
  }
  if (dist == "normal_pos") {
    return(draw_parameter(n, "normal_pos", mean = params$cost_bovine_slaughtered_mean, sd = params$cost_bovine_slaughtered_sd))
  }
  stop("Unknown slaughtered-animal value distribution.", call. = FALSE)
}

# Chaque bovin abattu reçoit son propre coût. Pour une distribution stochastique,
# les coûts individuels sont tirés indépendamment puis additionnés. Le traitement
# par blocs évite d'allouer un très grand vecteur lorsque beaucoup de bovins sont
# abattus dans une même year/répétition.
draw_bovine_slaughter_cost_summary <- function(n_animals, params, chunk_size = 100000L) {
  n_num <- suppressWarnings(as.numeric(n_animals))
  if (length(n_num) != 1L || !is.finite(n_num) || n_num < 0 || n_num != floor(n_num)) {
    stop("The number of slaughtered cattle must be an integer >= 0 for cost calculations.", call. = FALSE)
  }
  if (n_num == 0) return(list(total = 0, mean = 0))

  dist <- params$cost_bovine_slaughtered_dist %||% "fixe"
  if (identical(dist, "fixe")) {
    unit <- as.numeric(params$cost_bovine_slaughtered)
    return(list(total = n_num * unit, mean = unit))
  }

  chunk_size <- as.integer(max(1L, chunk_size))
  remaining <- n_num
  total <- 0
  while (remaining > 0) {
    n_chunk <- as.integer(min(remaining, chunk_size))
    individual_costs <- draw_bovine_slaughter_cost(n_chunk, params)
    total <- total + sum(individual_costs)
    remaining <- remaining - n_chunk
  }
  list(total = as.numeric(total), mean = as.numeric(total / n_num))
}

`%||%` <- function(a, b) if (!is.null(a)) a else b

# Devises proposées pour les coûts. Les calculs restent de simples montants
# numériques: ce choix définit uniquement l'unité monétaire du scénario.
# Aucune conversion de change n'est effectuée par l'application.
CURRENCY_CHOICES <- c(
  "Euro (EUR)" = "EUR",
  "US dollar (USD)" = "USD",
  "British pound (GBP)" = "GBP",
  "Swiss franc (CHF)" = "CHF",
  "Canadian dollar (CAD)" = "CAD",
  "Australian dollar (AUD)" = "AUD",
  "New Zealand dollar (NZD)" = "NZD",
  "Japanese yen (JPY)" = "JPY",
  "Chinese yuan renminbi (CNY)" = "CNY",
  "Indian rupee (INR)" = "INR",
  "Brazilian real (BRL)" = "BRL",
  "South African rand (ZAR)" = "ZAR",
  "Swedish krona (SEK)" = "SEK",
  "Norwegian krone (NOK)" = "NOK",
  "Danish krone (DKK)" = "DKK",
  "Polish zloty (PLN)" = "PLN",
  "Mexican peso (MXN)" = "MXN",
  "Singapore dollar (SGD)" = "SGD",
  "Hong Kong dollar (HKD)" = "HKD",
  "South Korean won (KRW)" = "KRW",
  "Turkish lira (TRY)" = "TRY",
  "UAE dirham (AED)" = "AED",
  "Saudi riyal (SAR)" = "SAR"
)

resolve_currency_code <- function(choice = "EUR") {
  choice <- toupper(trimws(as.character(choice %||% "EUR")))
  allowed <- unname(CURRENCY_CHOICES)
  if (length(choice) != 1L || is.na(choice) || !(choice %in% allowed)) return("EUR")
  choice
}

currency_suffix <- function(currency_code = "EUR") {
  paste0(" ", resolve_currency_code(currency_code))
}


# =====================================================================
# Age réel et 4 agrégats de calcul pour la surveillance par âge
# =====================================================================
# L'âge de la population reste suivi via age_days / age_months.
# Les quatre groupes sont dérivés automatiquement chaque year à partir de cet âge.
# Ils servent uniquement à l'affichage/calcul abattoir. L'état infectieux persistant
# est conservé dans l'état individuel exact du moteur.
SLAUGHTER_AGE_KEYS <- c("lt1", "age1_2", "age2_5", "age5plus")

SLAUGHTER_AGE_LABELS <- c(
  lt1 = "< 1 year",
  age1_2 = "1 - < 2 years",
  age2_5 = "2 - < 5 years",
  age5plus = ">= 5 years"
)

SLAUGHTER_INPUT_AGE_COLS <- c(
  lt1 = "n_examined_lt1",
  age1_2 = "n_examined_1_2",
  age2_5 = "n_examined_2_5",
  age5plus = "n_examined_5plus"
)

SLAUGHTER_REQUEST_COLS <- paste0("slaughter_requested_", SLAUGHTER_AGE_KEYS)
SLAUGHTER_COUNT_COLS <- paste0("slaughter_", SLAUGHTER_AGE_KEYS)
SLAUGHTER_LATENT_INF_COLS <- paste0("infected_age_", SLAUGHTER_AGE_KEYS)

slaughter_age_key <- function(age_months) {
  data.table::fcase(
    age_months < 12L, "lt1",
    age_months < 24L, "age1_2",
    age_months < 60L, "age2_5",
    default = "age5plus"
  )
}

slaughter_se_by_age <- function(params) {
  identical(as.character(params$slaughter_se_age_mode %||% "global"), "age")
}

slaughter_sp_by_age <- function(params) {
  identical(as.character(params$slaughter_sp_age_mode %||% "global"), "age")
}

slaughter_any_by_age <- function(params) {
  slaughter_se_by_age(params) || slaughter_sp_by_age(params)
}

validate_slaughter_age_reference_cases <- function() {
  probe_months <- c(0L, 11L, 12L, 23L, 24L, 59L, 60L, 180L)
  expected <- c(
    "lt1", "lt1", "age1_2", "age1_2",
    "age2_5", "age2_5", "age5plus", "age5plus"
  )
  observed <- slaughter_age_key(probe_months)

  if (!identical(as.character(observed), expected)) {
    stop("Internal error: slaughterhouse age-group boundaries are inconsistent.", call. = FALSE)
  }
  if (length(unique(unname(SLAUGHTER_INPUT_AGE_COLS))) != length(SLAUGHTER_AGE_KEYS)) {
    stop("Internal error: age-specific slaughterhouse columns are not unique.", call. = FALSE)
  }

  invisible(TRUE)
}

if (isTRUE(getOption("bovineSim.run_startup_selftests", FALSE))) validate_slaughter_age_reference_cases()


normalize_column_key <- function(x) {
  gsub("[^a-z0-9]", "", tolower(stringr::str_trim(as.character(x))))
}

guess_column_by_candidates <- function(column_names, candidates) {
  if (length(column_names) == 0L) return("")
  normalized <- normalize_column_key(column_names)
  candidate_normalized <- normalize_column_key(candidates)
  hit <- match(candidate_normalized, normalized, nomatch = 0L)
  hit <- hit[hit > 0L]
  if (length(hit) == 0L) "" else column_names[hit[1L]]
}

guess_inventory_column <- function(column_names, role = c("herd", "birth", "animal", "category")) {
  role <- match.arg(role)
  candidates <- switch(
    role,
    herd = c(
      "herd_id", "herdid", "herd", "farmid", "farm_id", "holding_id", "holdingid",
      "N..Sanitel.Troupeau", "ArrivalSanitaryUnitCode", "SanitaryUnitCode"
    ),
    birth = c(
      "birth_date", "birthdate", "date_of_birth", "dob", "Date.Naissance.Animal"
    ),
    animal = c(
      "animal_id", "animalid", "individual_id", "individualid", "ear_tag", "eartag",
      "Code.Marque.auriculaire.Animal"
    ),
    category = c(
      "category", "categorie", "catégorie", "herd_category", "herdcategory",
      "production_type", "productiontype", "herd_type", "herdtype", "type_troupeau"
    )
  )
  guess_column_by_candidates(column_names, candidates)
}

guess_movement_column <- function(column_names, role = c("source", "destination", "year", "n_animals")) {
  role <- match.arg(role)
  candidates <- switch(
    role,
    source = c(
      "source_herd_id", "sourceherdid", "source_herd", "sourceherd",
      "origin_herd_id", "originherdid", "origin", "provenance", "from_herd", "fromherd"
    ),
    destination = c(
      "destination_herd_id", "destinationherdid", "destination_herd", "destinationherd",
      "destination", "to_herd", "toherd", "arrival_herd_id", "arrivalherdid",
      "farmid", "farm_id", "herd"
    ),
    year = c("year", "movement_year", "movementyear", "annee", "year"),
    n_animals = c(
      "n_animals", "nanimals", "number_animals", "numberanimals", "nb_animals",
      "n_bovins", "nb_bovins", "headcount", "quantity", "count", "n"
    )
  )
  guess_column_by_candidates(column_names, candidates)
}

guess_exclusion_column <- function(column_names) {
  guess_column_by_candidates(
    column_names,
    c(
      "herd_id", "herdid", "herd", "farmid", "farm_id", "holding_id", "holdingid",
      "N..Sanitel.Troupeau", "ArrivalSanitaryUnitCode", "SanitaryUnitCode"
    )
  )
}

guess_slaughter_column <- function(column_names, role = c("herd", "year", "total")) {
  role <- match.arg(role)
  candidates <- switch(
    role,
    herd = c(
      "herd_id", "herdid", "herd", "farmid", "farm_id", "holding_id", "holdingid",
      "N..Sanitel.Troupeau", "ArrivalSanitaryUnitCode", "SanitaryUnitCode"
    ),
    year = c("year", "slaughter_year", "slaughteryear", "annee", "year"),
    total = c(
      "n_examined", "nexamined", "animals_examined", "animalsexamined",
      "total_examined", "totalexamined", "total_slaughtered", "total_slaughter",
      "n_slaughtered", "nslaughtered"
    )
  )
  guess_column_by_candidates(column_names, candidates)
}

read_inventory_file <- function(path, herd_col, birth_col, animal_col = NULL, category_col = NULL) {
  header <- names(data.table::fread(path, nrows = 0, check.names = FALSE, showProgress = FALSE))
  if (anyDuplicated(header) > 0L) {
    stop("The individual inventory contains duplicate column names.", call. = FALSE)
  }

  herd_col <- as.character(herd_col %||% "")
  birth_col <- as.character(birth_col %||% "")
  animal_col <- as.character(animal_col %||% "")
  category_col <- as.character(category_col %||% "")

  if (length(herd_col) != 1L || !nzchar(herd_col) || !(herd_col %in% header)) {
    stop("Select the inventory column corresponding to herd_id.", call. = FALSE)
  }
  if (length(birth_col) != 1L || !nzchar(birth_col) || !(birth_col %in% header)) {
    stop("Select the inventory column corresponding to birth_date.", call. = FALSE)
  }
  if (identical(herd_col, birth_col)) {
    stop("herd_id and birth_date must map to two different columns.", call. = FALSE)
  }
  if (nzchar(animal_col) && !(animal_col %in% header)) {
    stop("The selected animal_id column does not exist in the inventory.", call. = FALSE)
  }
  if (nzchar(animal_col) && animal_col %in% c(herd_col, birth_col)) {
    stop("animal_id must map to a column different from herd_id and birth_date.", call. = FALSE)
  }
  if (nzchar(category_col) && !(category_col %in% header)) {
    stop("The selected herd-category column does not exist in the inventory.", call. = FALSE)
  }
  if (nzchar(category_col) && category_col %in% c(herd_col, birth_col, animal_col)) {
    stop("Herd category must map to a column distinct from the other mapped variables.", call. = FALSE)
  }

  selected <- c(
    herd_col, birth_col,
    if (nzchar(animal_col)) animal_col else character(0),
    if (nzchar(category_col)) category_col else character(0)
  )
  canonical <- c(
    "herd_id", "birth_date",
    if (nzchar(animal_col)) "animal_id" else character(0),
    if (nzchar(category_col)) "herd_category" else character(0)
  )

  character_cols <- selected
  out <- data.table::fread(
    path,
    select = selected,
    colClasses = list(character = character_cols),
    keepLeadingZeros = TRUE,
    strip.white = FALSE,
    check.names = FALSE,
    showProgress = TRUE
  )
  data.table::setnames(out, selected, canonical)
  out[]
}

read_movements_file <- function(path, source_col, destination_col, year_col, n_animals_col) {
  header <- names(data.table::fread(path, nrows = 0, check.names = FALSE, showProgress = FALSE))
  if (anyDuplicated(header) > 0L) {
    stop("The movement file contains duplicate column names.", call. = FALSE)
  }

  selected <- as.character(c(source_col, destination_col, year_col, n_animals_col))
  roles <- c("source_herd_id", "destination_herd_id", "year", "n_animals")

  if (length(selected) != 4L || any(!nzchar(selected)) || any(!(selected %in% header))) {
    stop("Map the four required movement-file columns before running the simulation.", call. = FALSE)
  }
  if (anyDuplicated(selected) > 0L) {
    stop("The four movement variables must map to four different columns.", call. = FALSE)
  }

  out <- data.table::fread(
    path,
    select = selected,
    colClasses = list(character = c(source_col, destination_col, year_col)),
    keepLeadingZeros = TRUE,
    check.names = FALSE,
    showProgress = TRUE
  )
  data.table::setnames(out, selected, roles)
  out[]
}

read_exclusion_file <- function(path, herd_col) {
  raw <- readxl::read_excel(path, sheet = 1, col_types = "text", .name_repair = "minimal")
  header <- names(raw)
  if (anyDuplicated(header) > 0L) {
    stop("The herd-exclusion file contains duplicate column names.", call. = FALSE)
  }

  herd_col <- as.character(herd_col %||% "")
  if (length(herd_col) != 1L || !nzchar(herd_col) || !(herd_col %in% header)) {
    stop("Select the herd-exclusion-file column corresponding to herd_id.", call. = FALSE)
  }

  out <- data.table::as.data.table(raw)[, .(herd_id = as.character(get(herd_col)))]
  out[]
}

is_excel_input <- function(file_name) {
  ext <- tolower(tools::file_ext(as.character(file_name %||% "")))
  ext %in% c("xlsx", "xls")
}

read_generic_header <- function(path, file_name = NULL) {
  if (is_excel_input(file_name)) {
    return(names(readxl::read_excel(path, sheet = 1, n_max = 0, .name_repair = "minimal")))
  }
  names(data.table::fread(path, nrows = 0, check.names = FALSE, showProgress = FALSE))
}

read_dairy_herds_file <- function(path, file_name = NULL, herd_col) {
  header <- read_generic_header(path, file_name)
  if (anyDuplicated(header) > 0L) {
    stop("The dairy-herd file contains duplicate column names.", call. = FALSE)
  }
  herd_col <- as.character(herd_col %||% "")
  if (length(herd_col) != 1L || !nzchar(herd_col) || !(herd_col %in% header)) {
    stop("Select the dairy-herd-file column corresponding to herd_id.", call. = FALSE)
  }
  if (is_excel_input(file_name)) {
    raw <- readxl::read_excel(path, sheet = 1, col_types = "text", .name_repair = "minimal")
    out <- data.table::as.data.table(raw)[, .(herd_id = as.character(get(herd_col)))]
  } else {
    out <- data.table::fread(
      path, select = herd_col, colClasses = list(character = herd_col),
      keepLeadingZeros = TRUE, check.names = FALSE, showProgress = TRUE
    )
    data.table::setnames(out, herd_col, "herd_id")
  }
  out[, herd_id := stringr::str_trim(as.character(herd_id))]
  out <- out[!is.na(herd_id) & herd_id != ""]
  if (nrow(out) == 0L) stop("The dairy-herd file contains no usable herd_id.", call. = FALSE)
  if (anyDuplicated(out$herd_id) > 0L) {
    stop("The dairy-herd file contains duplicate herd_id values.", call. = FALSE)
  }
  out[]
}

normalize_category_value <- function(x) {
  tolower(stringr::str_squish(as.character(x %||% "")))
}

# Articulation entre le lait de tank et le testing classique.
# combined  : lait de tank + testing classique sur les autres troupeaux ;
# bulk_only : bulk milk only, sans testing classique sur sérum.
resolve_bulk_milk_program_mode <- function(params) {
  mode <- as.character(params$bulk_milk_program_mode %||% "combined")
  if (!(mode %in% c("combined", "bulk_only"))) {
    stop("Unknown bulk-milk programme mode.", call. = FALSE)
  }
  mode
}

classic_testing_enabled <- function(params) {
  !(isTRUE(params$enable_bulk_milk) &&
      identical(resolve_bulk_milk_program_mode(params), "bulk_only"))
}

# Population autorisée à entrer dans le programme classique.
# - sans lait de tank : tous les troupeaux ;
# - mode combiné     : uniquement les troupeaux non laitiers ;
# - lait de tank seul: aucun troupeau.
classic_herd_eligible <- function(data, params) {
  n <- nrow(data)
  if (n == 0L || !classic_testing_enabled(params)) return(rep(FALSE, n))

  out <- rep(TRUE, n)
  if (isTRUE(params$enable_bulk_milk) &&
      identical(resolve_bulk_milk_program_mode(params), "combined")) {
    dairy <- if ("is_dairy_herd" %in% names(data)) {
      dplyr::coalesce(as.logical(data$is_dairy_herd), FALSE)
    } else {
      rep(FALSE, n)
    }
    out <- !dairy
  }
  as.logical(out)
}


# Cross-cutting risk filter applied after annual programme scheduling.
# The filter does not create a composite score: the user activates only the
# desired criteria and chooses whether all selected criteria must be met (AND)
# or whether any selected criterion is sufficient (OR).
#
# At baseline (state 0, immediately before the first surveillance round), movement-based risk indicators
# are calculated directly from the selected historical movement year in the
# uploaded movement file and the baseline population. These historical
# movements are used only for risk classification at baseline; they do not
# propagate infection before the first surveillance round.
#
# From year 2 onward, movement-based risk indicators describe the simulated
# movement interval immediately preceding surveillance.
compute_risk_eligibility <- function(data, params) {
  n <- nrow(data)
  if (n == 0L) return(data)

  for (nm in c("risk_animals_received_prev", "risk_inbound_movements_prev", "risk_supplier_herds_prev")) {
    if (!(nm %in% names(data))) data[[nm]] <- 0L
    data[[nm]] <- as.integer(pmax(0, coalesce(data[[nm]], 0L)))
  }

  use_size <- isTRUE(params$risk_use_herd_size)
  use_received <- isTRUE(params$risk_use_animals_received)
  use_movements <- isTRUE(params$risk_use_inbound_movements)
  use_suppliers <- isTRUE(params$risk_use_supplier_herds)
  active <- c(use_size, use_received, use_movements, use_suppliers)

  size_min <- as.numeric(params$risk_herd_size_min %||% 0)
  size_max <- as.numeric(params$risk_herd_size_max %||% Inf)
  if (!is.finite(size_min) || size_min < 0 || (!is.infinite(size_max) && (!is.finite(size_max) || size_max < size_min))) {
    stop("Invalid herd-size parameters for the risk filter.", call. = FALSE)
  }

  size_met <- as.numeric(data$herdsize) >= size_min & as.numeric(data$herdsize) <= size_max
  received_met <- data$risk_animals_received_prev >= as.integer(params$risk_animals_received_min %||% 0L)
  movements_met <- data$risk_inbound_movements_prev >= as.integer(params$risk_inbound_movements_min %||% 0L)
  suppliers_met <- data$risk_supplier_herds_prev >= as.integer(params$risk_supplier_herds_min %||% 0L)

  data$risk_size_met <- if (use_size) size_met else NA
  data$risk_animals_received_met <- if (use_received) received_met else NA
  data$risk_inbound_movements_met <- if (use_movements) movements_met else NA
  data$risk_supplier_herds_met <- if (use_suppliers) suppliers_met else NA

  if (!isTRUE(params$enable_risk_filter)) {
    data$risk_criteria_met_n <- 0L
    data$risk_eligible_herd <- TRUE
    return(data)
  }
  if (!any(active)) {
    stop("The risk filter is enabled but no risk criterion is selected.", call. = FALSE)
  }

  mat <- cbind(size_met, received_met, movements_met, suppliers_met)[, active, drop = FALSE]
  data$risk_criteria_met_n <- as.integer(rowSums(mat))
  logic <- as.character(params$risk_logic %||% "and")
  if (identical(logic, "and")) {
    data$risk_eligible_herd <- rowSums(mat) == ncol(mat)
  } else if (identical(logic, "or")) {
    data$risk_eligible_herd <- rowSums(mat) >= 1L
  } else {
    stop("Unknown risk-criteria logic: use AND or OR.", call. = FALSE)
  }
  data
}

# Rotation propre au lait de tank. Une permutation fixe des troupeaux laitiers
# est attribuée dans chaque répétition. Le nombre nominal annuel est obtenu par
# différence des cibles cumulatives arrondies :
#   C_t = arrondi_arithmetique(t * N_laitiers * proportion / 100).
#
# La rotation est circulaire. Si la cible annuelle franchit la fin d'un cycle,
# les derniers troupeaux encore non testés de ce cycle sont sélectionnés puis le
# reliquat de la cible annuelle est pris au début du cycle suivant, dans la MEME
# année. Ainsi, le nombre annuel demandé est respecté (à l'arrondi près) tout en
# garantissant qu'aucun troupeau n'est retesté avant que tous les troupeaux du
# cycle précédent aient été couverts dans l'ordre de rotation.
#
# Exemples :
# - N=10 et 40 % : 4, 4, 4, 4, ... ; l'année 3 couvre les rangs 9,10 puis 1,2
#   du cycle suivant ;
# - N=11 et 20 % : 2, 2, 3, 2, 2 sur les cinq premières années ;
# - N=100 et 20 % : 20 troupeaux par année.
select_bulk_milk_rotation <- function(data, period, params) {
  out <- rep(FALSE, nrow(data))
  if (!isTRUE(params$enable_bulk_milk) || nrow(data) == 0L) return(out)

  pct <- suppressWarnings(as.numeric(params$bulk_milk_annual_percent %||% 20))
  if (!is.finite(pct) || pct <= 0 || pct > 100) {
    stop("The target annual proportion of dairy herds must be > 0 and <= 100%.", call. = FALSE)
  }

  dairy <- coalesce(data$is_dairy_herd, FALSE)
  valid_rank <- dairy &
    is.finite(data$dairy_rotation_rank) &
    is.finite(data$dairy_rotation_total) &
    data$dairy_rotation_rank >= 1L &
    data$dairy_rotation_total >= 1L

  if (!any(valid_rank)) return(out)

  total <- as.integer(data$dairy_rotation_total[valid_rank])
  rank <- as.integer(data$dairy_rotation_rank[valid_rank])
  period_i <- as.integer(period)
  if (!is.finite(period_i) || period_i < 1L) {
    stop("Internal error: invalid period for the bulk-milk rotation.", call. = FALSE)
  }

  selected <- logical(length(total))
  for (N in unique(total)) {
    idx_n <- which(total == N)
    cumulative_previous <- as.integer(floor((period_i - 1L) * N * pct / 100 + 0.5))
    cumulative_current <- as.integer(floor(period_i * N * pct / 100 + 0.5))
    target_n <- max(0L, cumulative_current - cumulative_previous)
    if (target_n <= 0L) next
    if (target_n > N) {
      stop("Internal error: annual bulk-milk rotation target exceeds the dairy-herd population.", call. = FALSE)
    }

    start0 <- cumulative_previous %% N
    relative0 <- (rank[idx_n] - 1L - start0) %% N
    selected[idx_n] <- relative0 < target_n
  }

  out[valid_rank] <- selected
  out
}

# Cas de référence déterministes pour la rotation lait de tank.
validate_bulk_milk_rotation_reference_cases <- function() {
  make_case <- function(n, pct, periods) {
    dat <- tibble::tibble(
      is_dairy_herd = rep(TRUE, n),
      dairy_rotation_rank = seq_len(n),
      dairy_rotation_total = rep(as.integer(n), n)
    )
    params <- list(enable_bulk_milk = TRUE, bulk_milk_annual_percent = pct)
    selected <- lapply(
      seq_len(periods),
      function(period) which(select_bulk_milk_rotation(dat, period, params))
    )
    list(counts = vapply(selected, length, integer(1)), selected = selected)
  }

  case_11 <- make_case(11L, 20, 5L)
  if (!identical(case_11$counts, c(2L, 2L, 3L, 2L, 2L)) ||
      !identical(sort(unique(unlist(case_11$selected))), seq_len(11L))) {
    stop("Internal error: bulk-milk rotation reference case 11 herds / 20% failed.", call. = FALSE)
  }

  case_100 <- make_case(100L, 20, 5L)
  if (any(case_100$counts != 20L) ||
      !identical(sort(unique(unlist(case_100$selected))), seq_len(100L))) {
    stop("Internal error: bulk-milk rotation reference case 100 herds / 20% failed.", call. = FALSE)
  }

  case_10_40 <- make_case(10L, 40, 4L)
  if (!identical(case_10_40$counts, c(4L, 4L, 4L, 4L)) ||
      !identical(case_10_40$selected[[1L]], 1:4) ||
      !identical(case_10_40$selected[[2L]], 5:8) ||
      !identical(case_10_40$selected[[3L]], c(1L, 2L, 9L, 10L)) ||
      !identical(case_10_40$selected[[4L]], 3:6)) {
    stop("Internal error: circular bulk-milk rotation reference case 10 herds / 40% failed.", call. = FALSE)
  }

  # À 20 %, les cinq premières years doivent couvrir chaque troupeau exactement
  # une fois avant tout nouveau cycle, y compris pour les petits effectifs.
  for (n_ref in 1:250) {
    case_20 <- make_case(as.integer(n_ref), 20, 5L)
    selected_5y <- unlist(case_20$selected, use.names = FALSE)
    if (length(selected_5y) != n_ref || anyDuplicated(selected_5y) > 0L ||
        !identical(sort(selected_5y), seq_len(n_ref))) {
      stop(paste0("Internal error: invalid 20% bulk-milk cycle for N=", n_ref, "."), call. = FALSE)
    }
  }

  # Contrôle général du nombre annuel demandé pour plusieurs tailles de population,
  # proportions et années. Ce test protège précisément les franchissements de cycle.
  for (n_ref in c(1L, 2L, 3L, 7L, 10L, 11L, 37L, 100L)) {
    for (pct_ref in c(10, 20, 33.3, 40, 50, 75, 100)) {
      case_ref <- make_case(n_ref, pct_ref, 12L)
      expected_counts <- vapply(seq_len(12L), function(yr) {
        as.integer(floor(yr * n_ref * pct_ref / 100 + 0.5) -
                     floor((yr - 1L) * n_ref * pct_ref / 100 + 0.5))
      }, integer(1))
      if (!identical(case_ref$counts, expected_counts)) {
        stop(
          paste0(
            "Internal error: annual bulk-milk target is not preserved for N=",
            n_ref, ", proportion=", pct_ref, "%."
          ),
          call. = FALSE
        )
      }
    }
  }

  invisible(TRUE)
}
if (isTRUE(getOption("bovineSim.run_startup_selftests", FALSE))) validate_bulk_milk_rotation_reference_cases()


read_slaughter_selected <- function(path, file_name = NULL, select, character_cols = character(0)) {
  character_cols <- intersect(as.character(character_cols), as.character(select))
  if (is_excel_input(file_name)) {
    raw <- readxl::read_excel(path, sheet = 1, col_types = "text", .name_repair = "minimal")
    missing <- setdiff(select, names(raw))
    if (length(missing) > 0L) {
      stop(
        paste0("Missing columns in the slaughterhouse file: ", paste(missing, collapse = ", ")),
        call. = FALSE
      )
    }
    out <- data.table::as.data.table(raw)[, ..select]
    for (col in character_cols) out[[col]] <- as.character(out[[col]])
    return(out[])
  }
  data.table::fread(
    path,
    select = select,
    colClasses = if (length(character_cols) > 0L) list(character = character_cols) else NULL,
    keepLeadingZeros = TRUE,
    check.names = FALSE,
    showProgress = TRUE
  )
}

read_slaughter_file <- function(path, use_age = FALSE, herd_col, year_col,
                                total_col = NULL, file_name = NULL) {
  header <- read_generic_header(path, file_name)
  if (anyDuplicated(header) > 0L) {
    stop("The slaughterhouse file contains duplicate column names.", call. = FALSE)
  }

  herd_col <- as.character(herd_col %||% "")
  year_col <- as.character(year_col %||% "")
  total_col <- as.character(total_col %||% "")

  if (length(herd_col) != 1L || !nzchar(herd_col) || !(herd_col %in% header)) {
    stop("Select the slaughterhouse-file column corresponding to herd_id.", call. = FALSE)
  }
  if (length(year_col) != 1L || !nzchar(year_col) || !(year_col %in% header)) {
    stop("Select the slaughterhouse-file column corresponding to Year.", call. = FALSE)
  }
  if (identical(herd_col, year_col)) {
    stop("herd_id and Year must map to two different columns in the slaughterhouse file.", call. = FALSE)
  }

  if (!isTRUE(use_age)) {
    if (length(total_col) != 1L || !nzchar(total_col) || !(total_col %in% header)) {
      stop("Select the slaughterhouse-file column corresponding to n_examined.", call. = FALSE)
    }
    if (total_col %in% c(herd_col, year_col)) {
      stop("herd_id, Year and n_examined must map to three different columns in the slaughterhouse file.", call. = FALSE)
    }

    out <- read_slaughter_selected(
      path, file_name = file_name, select = c(herd_col, year_col, total_col),
      character_cols = c(herd_col, year_col)
    )
    if (nrow(out) == 0L) {
      stop("The slaughterhouse file contains no data rows.", call. = FALSE)
    }
    data.table::setnames(
      out, c(herd_col, year_col, total_col), c("herd_id", "year", "n_examined")
    )
  } else {
    required_age_cols <- unname(SLAUGHTER_INPUT_AGE_COLS)
    if (herd_col %in% required_age_cols || year_col %in% required_age_cols) {
      stop("herd_id and Year must be distinct from the four age-class columns.", call. = FALSE)
    }
    missing <- setdiff(required_age_cols, header)
    if (length(missing) > 0L) {
      stop(
        paste0(
          "Age-stratified slaughterhouse mode requires exactly the four columns ",
          paste(required_age_cols, collapse = ", "),
          ". Missing columns: ", paste(missing, collapse = ", "), "."
        ),
        call. = FALSE
      )
    }
    if (nzchar(total_col) && !(total_col %in% header)) {
      stop("The selected optional total_examined column does not exist in the slaughterhouse file.", call. = FALSE)
    }
    if (nzchar(total_col) && total_col %in% c(herd_col, year_col, required_age_cols)) {
      stop("total_examined must be distinct from herd_id, Year and the four age-class columns.", call. = FALSE)
    }

    selected <- c(herd_col, year_col, required_age_cols, if (nzchar(total_col)) total_col else character(0))
    out <- read_slaughter_selected(
      path, file_name = file_name, select = selected,
      character_cols = c(herd_col, year_col)
    )
    if (nrow(out) == 0L) {
      stop("The slaughterhouse file contains no data rows.", call. = FALSE)
    }
    data.table::setnames(out, c(herd_col, year_col), c("herd_id", "year"))
    if (nzchar(total_col)) data.table::setnames(out, total_col, "total_examined")
  }

  out[, herd_id := stringr::str_trim(as.character(herd_id))]
  year_num <- suppressWarnings(as.numeric(out$year))
  bad_year <- !is.finite(year_num) | year_num <= 0 | abs(year_num - round(year_num)) > 1e-9
  if (any(bad_year)) {
    stop(
      paste0(
        "The Year variable in the slaughterhouse file contains ", sum(bad_year),
        " invalid value(s). Year must be a positive integer."
      ),
      call. = FALSE
    )
  }
  out[, year := as.character(as.integer(year_num))]
  out[]
}



format_distribution_label <- function(dist) {
  switch(
    as.character(dist),
    fixe = "Deterministic",
    uniforme = "Uniform",
    triangulaire = "Triangular",
    betapert = "BetaPERT",
    beta = "Beta",
    normal_pos = "Normal truncated at 0",
    as.character(dist)
  )
}


check_required_columns <- function(data, required, file_label) {
  missing <- setdiff(required, names(data))
  if (length(missing) > 0) {
    stop(
      paste0(
        "Missing columns in ", file_label, ": ",
        paste(missing, collapse = ", "),
        "\nPresent columns: ", paste(names(data), collapse = ", ")
      ),
      call. = FALSE
    )
  }
}


strict_nonnegative_count <- function(x, label) {
  num <- suppressWarnings(as.numeric(x))
  bad <- !is.finite(num) | num < 0
  if (any(bad)) {
    stop(
      paste0(
        label, " contains ", sum(bad),
        " missing, non-numeric, infinite or negative value(s)."
      ),
      call. = FALSE
    )
  }

  # Tous les effectifs du modèle représentent des bovins physiques :
  # aucune value fractionnaire n'est acceptée dans les fichiers d'entrée.
  too_large <- num > .Machine$integer.max
  if (any(too_large)) {
    stop(
      paste0(label, " contains ", sum(too_large), " value(s) above R's integer limit."),
      call. = FALSE
    )
  }

  non_integer <- abs(num - round(num)) > 1e-9
  if (any(non_integer)) {
    stop(
      paste0(
        label, " contains ", sum(non_integer),
        " non-integer value(s). A cattle count must be an integer."
      ),
      call. = FALSE
    )
  }

  as.integer(round(num))
}

validate_integer_count_columns <- function(data, columns, context = "") {
  prefix <- if (nzchar(context)) paste0(context, ": ") else ""
  present <- intersect(columns, names(data))
  for (nm in present) {
    num <- suppressWarnings(as.numeric(data[[nm]]))
    bad <- is.na(num) | !is.finite(num) | num < 0 | abs(num - round(num)) > 1e-9
    if (any(bad)) {
      stop(
        paste0(
          prefix, "count column '", nm,
          "' contains ", sum(bad),
          " invalid or non-integer value(s)."
        ),
        call. = FALSE
      )
    }
  }
  invisible(TRUE)
}

rhyper_vec <- function(nn, m, n, k) {
  nn <- suppressWarnings(as.integer(nn))
  if (length(nn) != 1L || is.na(nn) || nn < 0L) {
    stop("nn must be an integer >= 0 in rhyper_vec().", call. = FALSE)
  }
  if (length(m) != nn || length(n) != nn || length(k) != nn) {
    stop("Inconsistent lengths in rhyper_vec(): m, n and k must each contain exactly nn elements.", call. = FALSE)
  }
  if (nn == 0L) return(integer(0))
  m <- pmax(0L, as.integer(m))
  n <- pmax(0L, as.integer(n))
  k <- pmax(0L, as.integer(k))
  k <- pmin(k, m + n)

  # Les fonctions RNG de R vectorisent officiellement leurs paramètres numériques.
  # On n'utilise plus de boucle R comme repli : celle-ci conservait éventuellement
  # le flux aléatoire exact d'une ancienne version, mais pouvait multiplier le temps
  # de calcul par plusieurs ordres de grandeur. La distribution reste exactement
  # Hypergeom(m, n, k) ligne par ligne et la nouvelle version est reproductible avec
  # sa propre seed.
  as.integer(stats::rhyper(nn, m = m, n = n, k = k))
}


# Calcule le nombre d'animaux à tester selon la stratégie choisie.
# mode = "all" (tous), "percent" (pourcentage), "fixed" (nombre fixe).
compute_sample_size <- function(population, mode = "fixed", fixed_n = 20, percent = 100) {
  population_num <- suppressWarnings(as.numeric(population))
  if (any(!is.finite(population_num)) || any(population_num < 0) || any(population_num != floor(population_num))) {
    stop("The sampling population must contain only integers >= 0.", call. = FALSE)
  }
  population <- as.integer(population_num)
  mode <- as.character(mode %||% "fixed")
  if (length(mode) != 1L || !(mode %in% c("all", "percent", "fixed"))) {
    stop("Unknown sampling mode.", call. = FALSE)
  }

  if (identical(mode, "all")) return(population)

  if (identical(mode, "percent")) {
    percent <- suppressWarnings(as.numeric(percent))
    if (length(percent) != 1L || !is.finite(percent) || percent < 0 || percent > 100) {
      stop("Sampling percentage must be between 0 and 100.", call. = FALSE)
    }
    # Arrondi arithmétique au nombre entier d’animaux le plus proche.
    # Si le pourcentage est strictement positif et qu’au moins un bovin est
    # éligible, au moins un bovin est testé, y compris dans les petits troupeaux.
    n_selected <- floor(population * percent / 100 + 0.5)
    n_selected <- ifelse(percent > 0 & population > 0, pmax(1L, n_selected), n_selected)
    return(pmin(population, as.integer(n_selected)))
  }

  fixed_num <- suppressWarnings(as.numeric(fixed_n))
  if (length(fixed_num) != 1L || !is.finite(fixed_num) || fixed_num < 0 || fixed_num != floor(fixed_num)) {
    stop("The fixed number of animals to test must be an integer >= 0.", call. = FALSE)
  }
  pmin(population, as.integer(fixed_num))
}

# Sensitivity troupeau attendue (HSe) conditionnelle à l'état simulated du troupeau.
#
# Pour un troupeau réellement infecté et effectivement testé :
# - N = nombre de bovins éligibles au dépistage ;
# - I = nombre de bovins infectés parmi les bovins éligibles ;
# - n = nombre de bovins effectivement testés ;
# - s = sensibilité individuelle de la stratégie diagnostique pour un bovin infecté.
#
# Le nombre J de bovins infectés dans l'échantillon suit une loi
# hypergéométrique J ~ Hypergeom(I, N-I, n). Conditionnellement à J=j, la
# probabilité de ne détecter aucun bovin infecté est (1-s)^j. Ainsi :
# HSe = 1 - somme_j P(J=j) * (1-s)^j.
#
# Cette HSe ne dépend pas de la spécificité : un faux positif chez un bovin
# non infecté ne constitue pas une détection vraie de l'infection.
expected_herd_sensitivity <- function(eligible_population, infected_eligible, sample_size, individual_sensitivity) {
  N <- suppressWarnings(as.numeric(eligible_population))
  I <- suppressWarnings(as.numeric(infected_eligible))
  n <- suppressWarnings(as.numeric(sample_size))
  s <- clip01(suppressWarnings(as.numeric(individual_sensitivity)))

  lens <- c(length(N), length(I), length(n), length(s))
  target_len <- max(lens)
  if (target_len == 0L) return(numeric(0))
  if (any(!(lens %in% c(1L, target_len)))) {
    stop("Internal HSe error: incompatible lengths.", call. = FALSE)
  }
  N <- rep(N, length.out = target_len)
  I <- rep(I, length.out = target_len)
  n <- rep(n, length.out = target_len)
  s <- rep(s, length.out = target_len)

  out <- rep(NA_real_, target_len)
  for (idx in seq_len(target_len)) {
    if (!is.finite(N[idx]) || !is.finite(I[idx]) || !is.finite(n[idx]) || !is.finite(s[idx])) next
    if (N[idx] < 0 || I[idx] < 0 || n[idx] < 0 ||
        N[idx] != floor(N[idx]) || I[idx] != floor(I[idx]) || n[idx] != floor(n[idx])) {
      stop("Internal HSe error: N, I and n must be integers >= 0.", call. = FALSE)
    }
    N_i <- as.integer(N[idx])
    I_i <- min(as.integer(I[idx]), N_i)
    n_i <- min(as.integer(n[idx]), N_i)
    if (n_i <= 0L) next
    if (I_i <= 0L || s[idx] <= 0) {
      out[idx] <- 0
      next
    }
    if (s[idx] >= 1) {
      # Avec une sensibilité individuelle parfaite, la HSe est simplement la
      # probabilité d'échantillonner au moins un bovin infecté.
      out[idx] <- 1 - stats::dhyper(0L, m = I_i, n = N_i - I_i, k = n_i)
      next
    }
    j_min <- max(0L, n_i - (N_i - I_i))
    j_max <- min(I_i, n_i)
    j <- seq.int(j_min, j_max)
    p_j <- stats::dhyper(j, m = I_i, n = N_i - I_i, k = n_i)
    p_no_true_detection <- sum(p_j * (1 - s[idx])^j)
    out[idx] <- clip01(1 - p_no_true_detection)
  }
  out
}


# Sensitivity troupeau attendue pour la voie par pools, avant réalisation de
# l'échantillonnage et de la constitution aléatoire des pools.
#
# Pour un troupeau avec N bovins éligibles, I infectés éligibles et n bovins
# prélevés, cette fonction intègre exactement :
#   1) J, le nombre d'infectés dans l'échantillon (hypergéométrique) ;
#   2) leur répartition aléatoire sans remplacement dans les pools ;
#   3) la sensibilité du test de pool ;
#   4) la sensibilité du Individual Test 2 chez les bovins des pools positifs.
#
# Pour un pool contenant r infectés, la probabilité de n'obtenir aucune vraie
# détection à partir de ce pool vaut :
#   g(r) = 1                                      si r = 0
#          (1-Se_pool) + Se_pool*(1-Se2)^r        si r > 0
#
# Un programme dynamique calcule ensuite l'espérance de produit de ces g(r)
# sur la partition aléatoire des infectés entre pools. Aucune spécificité
# n'entre dans cette HSe vraie : un faux positif ne détecte pas un infecté.

HSE_POOL_DP_CACHE <- new.env(parent = emptyenv())

expected_herd_sensitivity_pool <- function(eligible_population, infected_eligible,
                                           sample_size, pool_size,
                                           pool_sensitivity,
                                           followup_sensitivity) {
  N <- suppressWarnings(as.numeric(eligible_population))
  I <- suppressWarnings(as.numeric(infected_eligible))
  n <- suppressWarnings(as.numeric(sample_size))
  se_pool <- clip01(suppressWarnings(as.numeric(pool_sensitivity)))
  se_follow <- clip01(suppressWarnings(as.numeric(followup_sensitivity)))

  lens <- c(length(N), length(I), length(n), length(se_pool), length(se_follow))
  target_len <- max(lens)
  if (target_len == 0L) return(numeric(0))
  if (any(!(lens %in% c(1L, target_len)))) {
    stop("Internal pool-HSe error: incompatible lengths.", call. = FALSE)
  }

  N <- rep(N, length.out = target_len)
  I <- rep(I, length.out = target_len)
  n <- rep(n, length.out = target_len)
  se_pool <- rep(se_pool, length.out = target_len)
  se_follow <- rep(se_follow, length.out = target_len)

  pool_size_num <- suppressWarnings(as.numeric(pool_size))
  if (length(pool_size_num) != 1L || !is.finite(pool_size_num) ||
      pool_size_num < 1 || pool_size_num != floor(pool_size_num)) {
    stop("Internal pool-HSe error: pool size must be an integer >= 1.", call. = FALSE)
  }
  pool_size <- as.integer(pool_size_num)

  out <- rep(NA_real_, target_len)
  valid <- is.finite(N) & is.finite(I) & is.finite(n) &
    is.finite(se_pool) & is.finite(se_follow)

  if (any(valid & (N < 0 | I < 0 | n < 0 |
                   N != floor(N) | I != floor(I) | n != floor(n)))) {
    stop("Internal pool-HSe error: N, I and n must be integers >= 0.", call. = FALSE)
  }

  N_i <- pmax(0L, as.integer(N))
  I_i <- pmin(pmax(0L, as.integer(I)), N_i)
  n_i <- pmin(pmax(0L, as.integer(n)), N_i)

  zero_idx <- valid & n_i > 0L & (I_i <= 0L | se_pool <= 0 | se_follow <= 0)
  out[zero_idx] <- 0

  calc_idx <- which(valid & n_i > 0L & I_i > 0L & se_pool > 0 & se_follow > 0)
  if (length(calc_idx) == 0L) return(out)

  # Si chaque pool contient un seul bovin, la voie est exactement équivalente
  # à une stratégie individuelle de sensibilité Se_pool * Se2.
  one_pool_animal <- calc_idx[n_i[calc_idx] > 0L & pool_size == 1L]
  if (length(one_pool_animal) > 0L) {
    out[one_pool_animal] <- expected_herd_sensitivity(
      eligible_population = N_i[one_pool_animal],
      infected_eligible = I_i[one_pool_animal],
      sample_size = n_i[one_pool_animal],
      individual_sensitivity = se_pool[one_pool_animal] * se_follow[one_pool_animal]
    )
  }

  calc_idx <- setdiff(calc_idx, one_pool_animal)
  if (length(calc_idx) == 0L) return(clip01(out))

  # Les Se sont communes par répétition-year et de nombreux troupeaux partagent
  # la même taille d'échantillon. On met donc en cache la distribution
  # conditionnelle de non-détection pour chaque combinaison (n, taille pool, Se).
  key <- paste(
    n_i[calc_idx],
    pool_size,
    sprintf("%.17g", se_pool[calc_idx]),
    sprintf("%.17g", se_follow[calc_idx]),
    sep = "|"
  )
  groups <- split(calc_idx, key)

  build_no_detection_by_j <- function(sample_n, max_j, pool_n, se_p, se_2) {
    sizes <- rep(pool_n, sample_n %/% pool_n)
    rem <- sample_n %% pool_n
    if (rem > 0L) sizes <- c(sizes, rem)

    # h[j+1] = probabilité moyenne de non-détection, conditionnellement à j
    # infectés répartis parmi les positions déjà traitées.
    h <- 1
    processed <- 0L

    for (b in sizes) {
      new_max <- min(max_j, processed + b)
      h_new <- numeric(new_max + 1L)

      for (j in 0:new_max) {
        r_min <- max(0L, j - processed)
        r_max <- min(b, j)
        r <- seq.int(r_min, r_max)

        p_r <- stats::dhyper(r, m = b, n = processed, k = j)
        g_r <- ifelse(
          r == 0L,
          1,
          (1 - se_p) + se_p * (1 - se_2)^r
        )
        h_new[j + 1L] <- sum(p_r * h[j - r + 1L] * g_r)
      }

      h <- h_new
      processed <- processed + b
    }
    h
  }

  for (idx_group in groups) {
    sample_n <- n_i[idx_group[1L]]
    se_p <- se_pool[idx_group[1L]]
    se_2 <- se_follow[idx_group[1L]]
    max_j_needed <- max(pmin(I_i[idx_group], n_i[idx_group]))
    complexity_budget <- suppressWarnings(as.numeric(getOption("bovineSim.pool_hse_exact_budget", 5000000)))
    if (!is.finite(complexity_budget) || complexity_budget < 10000) complexity_budget <- 5000000
    complexity_estimate <- as.numeric(sample_n) * as.numeric(max_j_needed)
    if (is.finite(complexity_estimate) && complexity_estimate > complexity_budget) {
      stop(
        paste0(
          "Exact pool-HSe calculation is too expensive for this scenario (estimated budget ",
          format(round(complexity_estimate), big.mark = " "), "). ",
          "Reduce sample/pool size or explicitly increase ",
          "options(bovineSim.pool_hse_exact_budget=...) if you accept a longer calculation."
        ),
        call. = FALSE
      )
    }
    cache_key <- paste(sample_n, pool_size, sprintf("%.17g", se_p), sprintf("%.17g", se_2), sep = "|")
    cached_h <- HSE_POOL_DP_CACHE[[cache_key]]
    if (is.null(cached_h) || length(cached_h) < max_j_needed + 1L) {
      h <- build_no_detection_by_j(
        sample_n = sample_n,
        max_j = max_j_needed,
        pool_n = pool_size,
        se_p = se_p,
        se_2 = se_2
      )
      HSE_POOL_DP_CACHE[[cache_key]] <- h
      if (length(ls(HSE_POOL_DP_CACHE, all.names = TRUE)) > 500L) {
        keep_key <- cache_key
        drop_keys <- setdiff(ls(HSE_POOL_DP_CACHE, all.names = TRUE), keep_key)
        if (length(drop_keys) > 0L) rm(list = drop_keys, envir = HSE_POOL_DP_CACHE)
      }
    } else {
      h <- cached_h[seq_len(max_j_needed + 1L)]
    }

    for (idx in idx_group) {
      j_min <- max(0L, n_i[idx] - (N_i[idx] - I_i[idx]))
      j_max <- min(I_i[idx], n_i[idx])
      j <- seq.int(j_min, j_max)
      p_j <- stats::dhyper(
        j,
        m = I_i[idx],
        n = N_i[idx] - I_i[idx],
        k = n_i[idx]
      )
      p_no_detection <- sum(p_j * h[j + 1L])
      out[idx] <- clip01(1 - p_no_detection)
    }
  }

  clip01(out)
}

# Contrôles mathématiques de référence indépendants du flux RNG.
# Les values ci-dessous ont été vérifiées par énumération exhaustive des petits
# échantillons et des répartitions possibles dans les pools.
validate_expected_pool_hse_reference_cases <- function() {
  got <- expected_herd_sensitivity_pool(
    eligible_population = c(5L, 5L, 10L),
    infected_eligible = c(2L, 2L, 3L),
    sample_size = c(3L, 5L, 3L),
    pool_size = 2L,
    pool_sensitivity = c(0.8, 0.8, 0.8),
    followup_sensitivity = c(0.7, 0.7, 0.7)
  )
  # Le troisième cas de référence ci-dessous utilise des pools de taille 2.
  expected <- c(0.57008, 0.79072, 0.4378826666666666)
  if (any(!is.finite(got)) || any(abs(got - expected) > 1e-10)) {
    stop("Internal error: analytical pool-HSe reference cases failed.", call. = FALSE)
  }

  got_single <- expected_herd_sensitivity_pool(
    eligible_population = 10L,
    infected_eligible = 3L,
    sample_size = 3L,
    pool_size = 1L,
    pool_sensitivity = 0.8,
    followup_sensitivity = 0.7
  )
  expected_single <- expected_herd_sensitivity(
    eligible_population = 10L,
    infected_eligible = 3L,
    sample_size = 3L,
    individual_sensitivity = 0.8 * 0.7
  )
  if (!isTRUE(all.equal(got_single, expected_single, tolerance = 1e-12))) {
    stop("Internal error: pool size 1 is not equivalent to the expected individual-testing result.", call. = FALSE)
  }
  invisible(TRUE)
}
if (isTRUE(getOption("bovineSim.run_startup_selftests", FALSE))) validate_expected_pool_hse_reference_cases()

# Cas de référence analytiques pour la HSe individuelle. Ces contrôles protègent
# l'effet de la taille d'échantillon ainsi que les combinaisons série/parallèle.
validate_expected_individual_hse_reference_cases <- function() {
  # Si tous les bovins sont testés, la non-détection de I infectés vaut (1-Se)^I.
  got_all <- expected_herd_sensitivity(
    eligible_population = 12L, infected_eligible = 3L,
    sample_size = 12L, individual_sensitivity = 0.8
  )
  expected_all <- 1 - (1 - 0.8)^3
  if (!isTRUE(all.equal(got_all, expected_all, tolerance = 1e-12))) {
    stop("Internal error: individual HSe full-sample reference case failed.", call. = FALSE)
  }

  # À état infectieux et Se identiques, augmenter l'échantillon ne peut pas
  # diminuer la probabilité analytique de vraie détection.
  curve <- expected_herd_sensitivity(
    eligible_population = 100L, infected_eligible = 8L,
    sample_size = c(10L, 20L, 30L, 40L, 60L, 100L),
    individual_sensitivity = 0.8
  )
  if (any(!is.finite(curve)) || any(diff(curve) < -1e-12)) {
    stop("Internal error: individual HSe is not monotone in sample size.", call. = FALSE)
  }

  se1 <- 0.75
  se2 <- 0.85
  se_series <- se1 * se2
  se_parallel <- 1 - (1 - se1) * (1 - se2)
  if (!(se_parallel >= se_series && se_series >= 0 && se_parallel <= 1)) {
    stop("Internal error: series/parallel sensitivity combination is inconsistent.", call. = FALSE)
  }
  invisible(TRUE)
}
if (isTRUE(getOption("bovineSim.run_startup_selftests", FALSE))) validate_expected_individual_hse_reference_cases()


# Cas de référence pour les values déterministes et les coûts individuels.
validate_deterministic_and_individual_cost_reference_cases <- function() {
  deterministic <- draw_distribution(7L, "fixe", central = 0.37)
  if (!identical(deterministic, rep(0.37, 7L))) {
    stop("Internal error: deterministic mode does not return exactly the entered value.", call. = FALSE)
  }

  fixed_params <- list(
    cost_bovine_slaughtered_dist = "fixe",
    cost_bovine_slaughtered = 1250
  )
  fixed_cost <- draw_bovine_slaughter_cost_summary(4L, fixed_params)
  if (!identical(fixed_cost$total, 5000) || !identical(fixed_cost$mean, 1250)) {
    stop("Internal error: deterministic individual slaughtered-animal cost is inconsistent.", call. = FALSE)
  }

  stochastic_params <- list(
    cost_bovine_slaughtered_dist = "normal_pos",
    cost_bovine_slaughtered_mean = 1000,
    cost_bovine_slaughtered_sd = 150
  )
  set.seed(314159L)
  individual <- draw_bovine_slaughter_cost(7L, stochastic_params)
  set.seed(314159L)
  aggregated <- draw_bovine_slaughter_cost_summary(7L, stochastic_params, chunk_size = 7L)
  if (!isTRUE(all.equal(aggregated$total, sum(individual), tolerance = 1e-12)) ||
      !isTRUE(all.equal(aggregated$mean, mean(individual), tolerance = 1e-12))) {
    stop("Internal error: aggregation of individual slaughtered-animal costs is inconsistent.", call. = FALSE)
  }
  invisible(TRUE)
}


# Deterministic economic pipeline reference cases.
#
# These checks protect the final costing layer independently of the stochastic
# disease process. They verify exact monetary consequences of known payable-cattle
# counts and explicitly verify that Monte Carlo repetitions are averaged, never
# summed, by the full-horizon optimization metric.
#
# This function is executed only after the complete application file has been
# sourced, so functions defined later in the source are available at execution.
validate_economic_pipeline_reference_cases <- function() {
  p <- list(
    master_seed = 123456L,
    currency_code = "EUR",
    cost_test1 = 25,
    cost_bulk_milk = 0,
    cost_test2 = 0,
    cost_vet_transport = 0,
    cost_sample_collection = 0,
    cost_bovine_slaughtered_dist = "fixe",
    cost_bovine_slaughtered = 1500,
    cost_bovine_slaughtered_mean = 1500,
    cost_bovine_slaughtered_sd = 0
  )

  reference_rows <- tibble::tibble(
    rep_id = 1:4,
    period = rep.int(1L, 4L),
    stage = rep.int("end", 4L),
    nb_bovins_abattus = c(0, 1, 100, 100),
    nb_bovins_abattus_facturables = c(0, 1, 100, 88),
    cull_cattle_slaughter_triggered_payable = c(0, 0, 0, 88),
    cull_cattle_farm_payable = c(0, 0, 100, 0),
    cull_cattle_reactor_only = c(0, 1, 0, 0),
    serology_primary_test_units = c(4, 0, 0, 0),
    bulk_milk_tested = c(0, 0, 0, 0),
    nb_bovins_test2 = c(0, 0, 0, 0),
    nb_vet_sampling_visits = c(0, 0, 0, 0),
    nb_individual_samples_collected = c(0, 0, 0, 0)
  )

  got <- add_costs_to_summaries(reference_rows, p)
  expected_culling <- c(0, 1500, 150000, 132000)

  if (!isTRUE(all.equal(
    as.numeric(got$cost_bovins_abattus_total),
    expected_culling,
    tolerance = 1e-12
  ))) {
    stop(
      "Internal economic reference error: deterministic culling costs are inconsistent with payable cattle counts.",
      call. = FALSE
    )
  }

  expected_source_costs <- cbind(
    slaughterhouse_triggered = c(0, 0, 0, 132000),
    on_farm_only = c(0, 0, 150000, 0),
    reactor_only = c(0, 1500, 0, 0)
  )
  observed_source_costs <- cbind(
    slaughterhouse_triggered = got$cost_culling_slaughterhouse_total,
    on_farm_only = got$cost_culling_farm_total,
    reactor_only = got$cost_culling_reactor_only_total
  )
  if (!isTRUE(all.equal(
    unname(as.matrix(observed_source_costs)),
    unname(as.matrix(expected_source_costs)),
    tolerance = 1e-12
  ))) {
    stop(
      "Internal economic reference error: culling-cost decomposition by detection source is inconsistent.",
      call. = FALSE
    )
  }

  # Four conventional Test-1 units at 25 EUR must cost exactly 100 EUR.
  if (!isTRUE(all.equal(as.numeric(got$cost_test1_total[1]), 100, tolerance = 1e-12)) ||
      !isTRUE(all.equal(as.numeric(got$cost_total[1]), 100, tolerance = 1e-12))) {
    stop(
      "Internal economic reference error: deterministic Test-1 costing is inconsistent.",
      call. = FALSE
    )
  }

  # 100 repetitions × 2 years × 1 payable animal/year at 1500 EUR.
  # Each repetition must have a full-horizon cost of 3000 EUR. The optimization
  # mean and median must therefore remain 3000 EUR, never 300,000 EUR.
  mc_rows <- tidyr::crossing(
    rep_id = seq_len(100L),
    period = 1:2
  ) %>%
    mutate(
      stage = "end",
      nb_bovins_abattus = 1,
      nb_bovins_abattus_facturables = 1,
      cull_cattle_slaughter_triggered_payable = 0,
      cull_cattle_farm_payable = 0,
      cull_cattle_reactor_only = 1,
      serology_primary_test_units = 0,
      bulk_milk_tested = 0,
      nb_bovins_test2 = 0,
      nb_vet_sampling_visits = 0,
      nb_individual_samples_collected = 0
    )

  mc_costed <- add_costs_to_summaries(mc_rows, p) %>%
    mutate(
      nb_infected_herds_all = 1,
      hse_whole_program_expected = 0.25,
      hse_whole_program_realized = 0.25,
      hse_scenario_program_expected = 0.25,
      hse_slaughter_program_expected = 0,
      nb_infected_herds_tested = 1,
      herd_sensitivity_expected = 0.25,
      nb_bovins_test1 = 0,
      nb_serology_herds_tested = 0,
      nb_bovins_age_eligible_test1 = 0
    )

  if (any(abs(mc_costed$cost_bovins_abattus_total - 1500) > 1e-12)) {
    stop(
      "Internal economic reference error: one-animal culling cost changed across Monte Carlo repetitions.",
      call. = FALSE
    )
  }

  opt <- optimization_metrics_from_summaries(mc_costed)
  if (nrow(opt) != 1L ||
      !isTRUE(all.equal(as.numeric(opt$cumulative_cost_mean), 3000, tolerance = 1e-12)) ||
      !isTRUE(all.equal(as.numeric(opt$cumulative_cost_median), 3000, tolerance = 1e-12)) ||
      !isTRUE(all.equal(as.numeric(opt$hse_detection_year1_expected_weighted), 0.25, tolerance = 1e-12)) ||
      !isTRUE(all.equal(as.numeric(opt$infected_herd_years_mean), 2, tolerance = 1e-12))) {
    stop(
      "Internal optimization reference error: cost averaging, year-1 HSe or infected herd-years are inconsistent.",
      call. = FALSE
    )
  }

  invisible(TRUE)
}

# Les autotests scientifiques ne sont pas exécutés inconditionnellement au chargement :
# une erreur scientifique doit être affichée par l'interface au lancement d'un scénario,
# et non faire disparaître le serveur Shiny avant même l'ouverture de la page.
.bovine_reference_checks <- new.env(parent = emptyenv())
.bovine_reference_checks$done <- FALSE

ensure_reference_self_checks <- function() {
  if (isTRUE(.bovine_reference_checks$done)) return(invisible(TRUE))
  validate_slaughter_age_reference_cases()
  validate_bulk_milk_rotation_reference_cases()
  validate_expected_pool_hse_reference_cases()
  validate_expected_individual_hse_reference_cases()
  validate_deterministic_and_individual_cost_reference_cases()
  validate_economic_pipeline_reference_cases()
  validate_slaughter_year_reference_cases()
  validate_baseline_risk_reference_cases()
  validate_core_clean_reference_cases()
  validate_core_movement_saturated_reference_cases()
  validate_input_parser_reference_cases()
  .bovine_reference_checks$done <- TRUE
  invisible(TRUE)
}


# Simulation explicite d'une voie par pools d'échantillons. Les bovins ont déjà
# été sélectionnés dans le troupeau; ils sont répartis aléatoirement, sans
# remplacement, en pools de taille maximale pool_size. Le dernier pool peut être
# plus petit. Le Test 1 est appliqué au pool; tous les bovins d'un pool positif
# passent ensuite au Individual Test 2.
simulate_sample_pool_screening <- function(sample_size, infected_sampled, pool_size,
                                           sensitivity_pool, specificity_pool) {
  lens <- c(length(sample_size), length(infected_sampled), length(sensitivity_pool),
            length(specificity_pool))
  n_rows <- max(lens)
  if (n_rows == 0L) return(tibble::tibble())
  if (any(!(lens %in% c(1L, n_rows)))) {
    stop("Internal pool error: incompatible lengths.", call. = FALSE)
  }
  sample_size <- rep(as.integer(sample_size), length.out = n_rows)
  infected_sampled <- rep(as.integer(infected_sampled), length.out = n_rows)
  se_pool <- clip01(rep(as.numeric(sensitivity_pool), length.out = n_rows))
  sp_pool <- clip01(rep(as.numeric(specificity_pool), length.out = n_rows))
  pool_size_num <- suppressWarnings(as.numeric(pool_size))
  if (length(pool_size_num) != 1L || !is.finite(pool_size_num) || pool_size_num < 1 ||
      pool_size_num != floor(pool_size_num)) {
    stop("Maximum pool size must be an integer >= 1.", call. = FALSE)
  }
  pool_size <- as.integer(pool_size_num)

  out <- tibble::tibble(
    pool_n = integer(n_rows),
    pool_infected_n = integer(n_rows),
    pool_positive_n = integer(n_rows),
    pool_true_positive_n = integer(n_rows),
    pool_false_positive_n = integer(n_rows),
    animals_in_positive_pools = integer(n_rows),
    infected_in_positive_pools = integer(n_rows),
    noninfected_in_positive_pools = integer(n_rows)
  )

  for (i in seq_len(n_rows)) {
    n_i <- pmax(0L, sample_size[i])
    inf_i <- pmin(pmax(0L, infected_sampled[i]), n_i)
    if (n_i <= 0L) next
    sizes <- rep(pool_size, n_i %/% pool_size)
    rem <- n_i %% pool_size
    if (rem > 0L) sizes <- c(sizes, rem)
    if (length(sizes) == 0L) next

    rem_inf <- inf_i
    rem_non <- n_i - inf_i
    out$pool_n[i] <- length(sizes)

    for (b in sizes) {
      inf_pool <- as.integer(stats::rhyper(1L, m = rem_inf, n = rem_non, k = b))
      non_pool <- as.integer(b - inf_pool)
      rem_inf <- rem_inf - inf_pool
      rem_non <- rem_non - non_pool
      contains_infected <- inf_pool > 0L
      if (contains_infected) out$pool_infected_n[i] <- out$pool_infected_n[i] + 1L

      p_pool_positive <- if (contains_infected) se_pool[i] else (1 - sp_pool[i])
      pool_positive <- stats::rbinom(1L, size = 1L, prob = p_pool_positive) == 1L

      if (pool_positive) {
        out$pool_positive_n[i] <- out$pool_positive_n[i] + 1L
        out$animals_in_positive_pools[i] <- out$animals_in_positive_pools[i] + b
        out$infected_in_positive_pools[i] <- out$infected_in_positive_pools[i] + inf_pool
        out$noninfected_in_positive_pools[i] <- out$noninfected_in_positive_pools[i] + non_pool
        if (contains_infected) {
          out$pool_true_positive_n[i] <- out$pool_true_positive_n[i] + 1L
        } else {
          out$pool_false_positive_n[i] <- out$pool_false_positive_n[i] + 1L
        }
      }
    }
  }
  out
}


# =====================================================================
# État démographique et infectieux persistant par cohorte d'âge
# =====================================================================
# Une cohorte est définie par son âge exact simulated (days et mois révolus),
# son effectif total et son nombre d'infectés. Il n'existe plus de classes
# d'âge infectieuses persistantes : les 4 groupes abattoir sont uniquement
# des agrégats calculés à la demande.



deep_validation_enabled <- function() {
  isTRUE(getOption("bovineSim.deep_validation", FALSE))
}














# Cas de référence déterministes du moteur d'âge exact. Ils sont exécutés une
# seule fois au premier lancement de simulation via ensure_reference_self_checks().



prepare_tub <- function(tub_raw, extension8_raw, reference_date,
                        exclude_belgian_fattening_0151 = FALSE,
                        test_age_min_days = 1L, test_age_max_days = 36525L,
                        progress_callback = NULL) {
  progress <- function(frac, detail) {
    if (is.function(progress_callback)) progress_callback(frac, detail)
    invisible(NULL)
  }

  check_required_columns(tub_raw, c("herd_id", "birth_date"), "individual inventory")

  reference_date <- as.Date(reference_date)
  if (is.na(reference_date)) stop("The inventory reference date is invalid.", call. = FALSE)
  reference_idate <- data.table::as.IDate(reference_date)
  ref_y <- as.integer(format(reference_date, "%Y"))
  ref_m <- as.integer(format(reference_date, "%m"))
  ref_d <- as.integer(format(reference_date, "%d"))

  progress(0.05, "Inventory: essential columns...")
  src <- data.table::as.data.table(tub_raw)

  if ("animal_id" %in% names(src)) {
    animal_id <- trimws(as.character(src[["animal_id"]]))
    valid_id <- !is.na(animal_id) & nzchar(animal_id)
    if (any(valid_id)) {
      n_duplicate_animals <- sum(valid_id) - data.table::uniqueN(animal_id[valid_id])
      if (n_duplicate_animals > 0L) {
        stop(
          paste0("The inventory contains ", n_duplicate_animals,
                 " duplicate animal identifier(s). Correct the inventory before simulation."),
          call. = FALSE
        )
      }
    }
  }

  has_herd_category <- "herd_category" %in% names(src)
  farmid <- trimws(as.character(src[["herd_id"]]))
  birth_text <- as.character(src[["birth_date"]])
  herd_category <- if (has_herd_category) {
    trimws(gsub("[[:space:]]+", " ", as.character(src[["herd_category"]])))
  } else {
    rep.int(NA_character_, length(farmid))
  }

  missing_farmid <- is.na(farmid) | !nzchar(farmid)
  if (any(missing_farmid)) {
    stop(paste0("The inventory contains ", sum(missing_farmid), " animal(s) without herd_id."), call. = FALSE)
  }

  progress(0.18, "Inventory: validating dates...")
  birth_date <- parse_birth_dates_strict(birth_text)
  future_birth <- birth_date > reference_idate
  if (any(future_birth)) {
    stop(
      paste0(sum(future_birth),
             " animal(s) have a birth date after the inventory reference date."),
      call. = FALSE
    )
  }

  birth_y <- as.integer(substr(birth_text, 1L, 4L))
  birth_m <- as.integer(substr(birth_text, 6L, 7L))
  birth_d <- as.integer(substr(birth_text, 9L, 10L))
  age_months <- (ref_y - birth_y) * 12L + (ref_m - birth_m) - as.integer(birth_d > ref_d)
  age_days <- as.integer(reference_idate - birth_date)

  test_age_min_days <- as.integer(test_age_min_days)
  test_age_max_days <- as.integer(test_age_max_days)
  if (!is.finite(test_age_min_days) || !is.finite(test_age_max_days) ||
      test_age_min_days < 1L || test_age_max_days < test_age_min_days) {
    stop("Invalid testing-age range during inventory preparation.", call. = FALSE)
  }
  dt <- data.table::data.table(
    farmid = farmid,
    age_months = as.integer(age_months),
    age_days = as.integer(age_days),
    herd_category = herd_category
  )
  rm(farmid, birth_text, birth_date, birth_y, birth_m, birth_d,
     age_months, age_days, herd_category)

  progress(0.36, "Inventory: exclusions and categories...")
  if (has_herd_category) {
    cat_pairs <- unique(dt[
      !is.na(herd_category) & nzchar(herd_category),
      .(farmid, herd_category)
    ])
    if (nrow(cat_pairs) > 0L) {
      cat_pairs[, category_norm := normalize_category_value(herd_category)]
      bad_cat <- cat_pairs[, .(n_norm = data.table::uniqueN(category_norm)), by = farmid][n_norm > 1L]
      if (nrow(bad_cat) > 0L) {
        fid <- bad_cat$farmid[[1L]]
        vals <- cat_pairs[farmid == fid, herd_category]
        stop(
          paste0("Herd ", fid,
                 " has multiple incompatible category values: ",
                 paste(vals, collapse = ", "), "."),
          call. = FALSE
        )
      }
      category_map <- cat_pairs[, .(herd_category = herd_category[[1L]]), by = farmid]
    } else {
      category_map <- data.table::data.table(farmid = character(0), herd_category = character(0))
    }
  } else {
    category_map <- data.table::data.table(farmid = character(0), herd_category = character(0))
  }

  keep_ids <- unique(dt$farmid)
  if (!is.null(extension8_raw) && nrow(extension8_raw) > 0L) {
    check_required_columns(extension8_raw, "herd_id", "herd-exclusion file")
    ext_ids <- unique(trimws(as.character(extension8_raw[["herd_id"]])))
    ext_ids <- ext_ids[!is.na(ext_ids) & nzchar(ext_ids)]
    if (length(ext_ids) == 0L) {
      stop("The herd-exclusion file contains no usable herd_id.", call. = FALSE)
    }
    n_exclusion_matched <- sum(ext_ids %chin% keep_ids)
    if (n_exclusion_matched == 0L) {
      stop("No herd_id in the herd-exclusion file matches the inventory.", call. = FALSE)
    }
    keep_ids <- keep_ids[!(keep_ids %chin% ext_ids)]
  }
  if (isTRUE(exclude_belgian_fattening_0151)) {
    keep_ids <- keep_ids[!endsWith(keep_ids, "-0151")]
  }
  dt <- dt[farmid %chin% keep_ids]
  if (nrow(dt) == 0L) return(data.frame())

  # Les slots sont triés par troupeau et gardent chaque âge individuel exact.
  # Aucun petit data.frame par troupeau n'est construit.
  progress(0.52, "Inventory: indexing cattle slots...")
  data.table::setorder(dt, farmid)
  herd_ids <- sort(unique(as.character(dt$farmid)))
  dt[, herd_idx := match(farmid, herd_ids)]
  if (anyNA(dt$herd_idx)) stop("Internal error: herd index missing from slots.", call. = FALSE)

  slot_template <- list(
    herd_idx = as.integer(dt$herd_idx),
    age_months = as.integer(dt$age_months),
    age_days = as.integer(dt$age_days)
  )
  herdsize_vec <- tabulate(slot_template$herd_idx, nbins = length(herd_ids))
  slot_template$herd_start <- as.integer(cumsum(c(1L, head(herdsize_vec, -1L))))
  slot_template$herd_end <- as.integer(cumsum(herdsize_vec))
  slot_template$herdsize <- as.integer(herdsize_vec)
  slot_template$n_slots <- as.integer(length(slot_template$herd_idx))

  progress(0.68, "Inventory: herd summaries...")
  elig <- dt$age_days >= test_age_min_days & dt$age_days <= test_age_max_days
  am <- dt$age_months
  h <- dt$herd_idx
  H <- length(herd_ids)

  pop_lt1 <- tabulate(h[am < 12L], nbins = H)
  pop_1_2 <- tabulate(h[am >= 12L & am < 24L], nbins = H)
  pop_2_5 <- tabulate(h[am >= 24L & am < 60L], nbins = H)
  pop_5p <- tabulate(h[am >= 60L], nbins = H)
  elig_lt1 <- tabulate(h[elig & am < 12L], nbins = H)
  elig_1_2 <- tabulate(h[elig & am >= 12L & am < 24L], nbins = H)
  elig_2_5 <- tabulate(h[elig & am >= 24L & am < 60L], nbins = H)
  elig_5p <- tabulate(h[elig & am >= 60L], nbins = H)
  elig_n <- tabulate(h[elig], nbins = H)
  over15 <- tabulate(h[am > 180L], nbins = H)
  age_sum <- as.numeric(rowsum(as.numeric(am), h, reorder = FALSE)[, 1L])

  bundle <- data.table::data.table(
    farmid = herd_ids,
    herd_idx = seq_len(H),
    herdsize = as.integer(herdsize_vec),
    population_lt1 = as.integer(pop_lt1),
    population_age1_2 = as.integer(pop_1_2),
    population_age2_5 = as.integer(pop_2_5),
    population_age5plus = as.integer(pop_5p),
    eligible_test_lt1 = as.integer(elig_lt1),
    eligible_test_age1_2 = as.integer(elig_1_2),
    eligible_test_age2_5 = as.integer(elig_2_5),
    eligible_test_age5plus = as.integer(elig_5p),
    nb_test_age_eligible = as.integer(elig_n),
    population_over15_initial = as.integer(over15),
    mean_age_months = age_sum / pmax(1, as.numeric(herdsize_vec))
  )

  if (nrow(category_map) > 0L) {
    bundle <- merge(bundle, category_map, by = "farmid", all.x = TRUE, sort = FALSE)
  } else {
    bundle[, herd_category := NA_character_]
  }
  data.table::setorder(bundle, herd_idx)

  for (nm in SLAUGHTER_LATENT_INF_COLS) data.table::set(bundle, j = nm, value = 0L)
  bundle[, `:=`(
    positive_anim_eligible = 0L,
    renewed_young_anim = 0L
  )]

  out <- as.data.frame(bundle, stringsAsFactors = FALSE)
  attr(out, "slot_template") <- slot_template
  progress(1.00, "Inventory: complete.")
  out
}


build_age_demography <- function(initial_age_months, n_years,
                                 test_age_min_days, test_age_max_days,
                                 reference_date) {
  # Cette fonction conserve uniquement la chronologie et les bornes nécessaires.
  # L'âge est calculé au départ puis incrémenté d'un an à chaque transition annuelle.
  if (is.null(initial_age_months) || length(initial_age_months) == 0L) {
    stop("Initial ages are unavailable.", call. = FALSE)
  }
  n_years <- as.integer(n_years)
  test_age_min_days <- as.integer(test_age_min_days)
  test_age_max_days <- as.integer(test_age_max_days)
  reference_date <- as.Date(reference_date)
  if (is.na(reference_date)) stop("Invalid inventory reference date.", call. = FALSE)
  if (!is.finite(n_years) || n_years < 1L) stop("The number of years must be an integer >= 1.", call. = FALSE)
  if (n_years > 30L) stop("The number of years must be <= 30.", call. = FALSE)
  if (!is.finite(test_age_min_days) || !is.finite(test_age_max_days) ||
      test_age_min_days < 1L || test_age_max_days < test_age_min_days) {
    stop("Invalid testing-age range: the minimum must be >= 1 day.", call. = FALSE)
  }
  period_dates <- seq.Date(reference_date, by = "year", length.out = n_years)
  year_step_days <- if (n_years > 1L) as.integer(diff(period_dates)) else integer(0)
  out <- tibble::tibble(period = seq_len(n_years), period_date = period_dates)
  attr(out, "test_age_min_days") <- test_age_min_days
  attr(out, "test_age_max_days") <- test_age_max_days
  attr(out, "year_step_days") <- year_step_days
  attr(out, "max_age_months") <- 180L
  attr(out, "reference_date") <- reference_date
  out
}



# Trajectoire démographique saine compacte, commune à toutes les répétitions.
# Les âges restent exacts (mois révolus + days) ; seuls les agrégats numériques
# sont conservés pour les troupeaux qui n'ont jamais divergé de la référence.

# Matérialisation paresseuse d'un âge sain exact. Elle n'est appelée que si un
# troupeau auparavant statique reçoit sa première infection par mouvement.









# Vérifie que le chemin rapide « référence saine partagée » produit exactement
# les mêmes agrégats d'âge que le chemin complet sur les mêmes cohortes exactes.
# Ce contrôle est déterministe et protège l'optimisation statique+delta.




validate_infected_age_snapshot <- function(data) {
  # Les nombres d'infectés par âge sont déjà issus de l'état persistant exact.
  # Cette fonction ne tire rien : elle vérifie uniquement les invariants associés.
  if (nrow(data) == 0L) return(invisible(TRUE))
  latent_sum <- rowSums(data[, SLAUGHTER_LATENT_INF_COLS, drop = FALSE], na.rm = TRUE)
  if (any(latent_sum != as.integer(data$total_positive_anim))) {
    stop("Internal error: age-aggregated infected counts do not preserve total_positive_anim.", call. = FALSE)
  }
  if (any(data$positive_anim_eligible < 0L |
          data$positive_anim_eligible > data$total_positive_anim |
          data$positive_anim_eligible > data$nb_test_age_eligible)) {
    stop("Internal error: number of infected cattle eligible for testing is inconsistent.", call. = FALSE)
  }
  invisible(TRUE)
}



initialize_slaughter_inputs <- function(tub) {
  out <- tub
  out$slaughter_total_input_raw <- 0L
  out$slaughter_total_corrected <- 0L
  for (key in SLAUGHTER_AGE_KEYS) {
    out[[paste0("slaughter_requested_", key)]] <- 0L
    out[[paste0("slaughter_", key)]] <- 0L
  }
  out
}

prepare_slaughter_engine <- function(slaughter_raw, tub, use_age = FALSE) {
  if (is.null(slaughter_raw) || nrow(slaughter_raw) == 0L) {
    return(list(slaughter_by_year = list()))
  }

  check_required_columns(slaughter_raw, c("herd_id", "year"), "slaughterhouse file")
  sl <- data.table::copy(data.table::as.data.table(slaughter_raw))
  sl[, herd_id := stringr::str_trim(as.character(herd_id))]
  sl[, year := as.character(year)]
  sl <- sl[!is.na(herd_id) & herd_id != ""]

  if (nrow(sl) == 0L) {
    stop(
      "The slaughterhouse file contains no row with a usable herd_id. Disable slaughterhouse surveillance if no records are available.",
      call. = FALSE
    )
  }

  model_pos <- match(sl$herd_id, as.character(tub$farmid))
  sl[, herd_idx := as.integer(tub$herd_idx[model_pos])]

  if (!isTRUE(use_age)) {
    check_required_columns(sl, "n_examined", "slaughterhouse file")
    sl[, n_examined := strict_nonnegative_count(
      n_examined,
      "The n_examined variable in the slaughterhouse file"
    )]

    sim <- sl[!is.na(herd_idx), .(
      slaughter_total_input_raw = sum(as.numeric(n_examined), na.rm = TRUE)
    ), by = .(year, herd_idx)]
    sim[, slaughter_total_input_raw := strict_nonnegative_count(
      slaughter_total_input_raw,
      "Consolidated n_examined total by herd_id × Year"
    )]
  } else {
    required_age_cols <- unname(SLAUGHTER_INPUT_AGE_COLS)
    check_required_columns(sl, required_age_cols, "age-specific slaughterhouse file")
    for (nm in required_age_cols) {
      data.table::set(
        sl, j = nm,
        value = strict_nonnegative_count(
          sl[[nm]],
          paste0("Column ", nm, " from the age-specific slaughterhouse file")
        )
      )
    }

    detailed_total <- as.integer(rowSums(sl[, ..required_age_cols]))
    if ("total_examined" %in% names(sl)) {
      declared_total <- strict_nonnegative_count(
        sl$total_examined,
        "The total_examined variable in the age-specific slaughterhouse file"
      )
      mismatch <- declared_total != detailed_total
      if (any(mismatch)) {
        stop(
          paste0(
            "total_examined does not equal the sum of the four age classes for ",
            sum(mismatch), " row(s)."
          ),
          call. = FALSE
        )
      }
    }

    sim <- sl[!is.na(herd_idx), lapply(.SD, function(x) {
      sum(as.numeric(x), na.rm = TRUE)
    }), by = .(year, herd_idx), .SDcols = required_age_cols]
    for (nm in required_age_cols) {
      data.table::set(
        sim, j = nm,
        value = strict_nonnegative_count(
          sim[[nm]], paste0("The consolidated total ", nm, " by herd_id × Year")
        )
      )
    }

    for (key in SLAUGHTER_AGE_KEYS) {
      src <- SLAUGHTER_INPUT_AGE_COLS[[key]]
      data.table::setnames(sim, src, paste0("slaughter_requested_", key))
    }
    sim[, slaughter_total_input_raw := rowSums(.SD), .SDcols = SLAUGHTER_REQUEST_COLS]
    sim[, slaughter_total_input_raw := strict_nonnegative_count(
      slaughter_total_input_raw,
      "The consolidated total across age classes by herd_id × Year"
    )]
  }

  if (nrow(sim) == 0L) {
    return(list(slaughter_by_year = list()))
  }

  data.table::setorder(sim, year, herd_idx)
  by_year <- split(sim, sim$year)
  H <- nrow(tub)
  by_year <- lapply(by_year, function(z) {
    # Direct herd_idx -> row lookup avoids match() across every herd in every
    # repetition-year. herd_idx is unique within a consolidated historical year.
    lookup <- integer(H)
    if (nrow(z) > 0L) lookup[as.integer(z$herd_idx)] <- seq_len(nrow(z))
    attr(z, "herd_row_lookup") <- lookup
    z
  })
  list(slaughter_by_year = by_year)
}

apply_slaughter_year_inputs <- function(data, slaughter_by_year, selected_year, use_age = FALSE) {
  n <- nrow(data)
  # data is a fresh slice of the immutable clean repetition template. Slaughter
  # input columns therefore already start at zero; re-zeroing them here created
  # ten full-length vectors per repetition-year without changing any value.

  if (n == 0L || is.null(selected_year) || length(selected_year) == 0L ||
      is.na(selected_year) || !nzchar(as.character(selected_year))) {
    return(data)
  }

  tab <- slaughter_by_year[[as.character(selected_year)]]
  if (is.null(tab) || nrow(tab) == 0L) return(data)

  lookup <- attr(tab, "herd_row_lookup", exact = TRUE)
  if (!is.null(lookup) && length(lookup) >= max(as.integer(data$herd_idx), 0L, na.rm = TRUE)) {
    pos <- lookup[as.integer(data$herd_idx)]
    hit <- pos > 0L
  } else {
    # Backward-compatible fallback for prepared_static created by older engines.
    pos <- match(as.integer(data$herd_idx), as.integer(tab$herd_idx))
    hit <- !is.na(pos)
  }
  if (!any(hit)) return(data)

  data$slaughter_total_input_raw[hit] <- as.integer(tab$slaughter_total_input_raw[pos[hit]])

  if (!isTRUE(use_age)) {
    data$slaughter_total_corrected <- pmin(
      as.integer(data$herdsize),
      pmax(0L, as.integer(data$slaughter_total_input_raw))
    )
    return(data)
  }

  for (key in SLAUGHTER_AGE_KEYS) {
    req <- paste0("slaughter_requested_", key)
    use <- paste0("slaughter_", key)
    pop <- paste0("population_", key)
    data[[req]][hit] <- as.integer(tab[[req]][pos[hit]])
    data[[use]] <- pmin(
      as.integer(data[[pop]]),
      pmax(0L, as.integer(data[[req]]))
    )
  }
  data$slaughter_total_corrected <- as.integer(
    rowSums(data[, SLAUGHTER_COUNT_COLS, drop = FALSE], na.rm = TRUE)
  )
  data
}


validate_slaughter_year_reference_cases <- function() {
  tub <- tibble::tibble(
    farmid = c("H1", "H2"),
    herd_idx = c(1L, 2L),
    herdsize = c(10L, 5L)
  )
  raw <- data.table::data.table(
    herd_id = c("H1", "H1", "H1", "H2"),
    year = c("2020", "2021", "2021", "2021"),
    n_examined = c(3L, 7L, 1L, 2L)
  )
  engine <- prepare_slaughter_engine(raw, tub, use_age = FALSE)
  dat <- initialize_slaughter_inputs(tub)
  got <- apply_slaughter_year_inputs(dat, engine$slaughter_by_year, "2021", use_age = FALSE)
  if (!identical(as.integer(got$slaughter_total_input_raw), c(8L, 2L)) ||
      !identical(as.integer(got$slaughter_total_corrected), c(8L, 2L))) {
    stop("Internal error: consolidation or year-specific application of slaughterhouse data failed.", call. = FALSE)
  }

  # Joint historical-year bootstrap reference cases.
  # Movement and slaughterhouse inputs overlap in 2020-2021 only, so every
  # selected year must come from that intersection. Movement and slaughterhouse
  # selected years must be identical in every surveillance year, including
  # year 1 where movement data are used for baseline risk classification only.
  j1 <- joint_historical_year_sequences(
    n_years = 4L, n_rep = 12L, master_seed = 12345L,
    movement_years = c("2019", "2020", "2021"),
    slaughter_years = c("2020", "2021", "2022"),
    consider_slaughter = TRUE
  )
  j2 <- joint_historical_year_sequences(
    n_years = 4L, n_rep = 12L, master_seed = 12345L,
    movement_years = c("2019", "2020", "2021"),
    slaughter_years = c("2020", "2021", "2022"),
    consider_slaughter = TRUE
  )
  j_short <- joint_historical_year_sequences(
    n_years = 4L, n_rep = 5L, master_seed = 12345L,
    movement_years = c("2019", "2020", "2021"),
    slaughter_years = c("2020", "2021", "2022"),
    consider_slaughter = TRUE
  )

  s1 <- j1$slaughter
  m1 <- j1$movement
  paired <- merge(
    m1, s1,
    by = c("rep_id", "period"),
    suffixes = c("_movement", "_slaughter"),
    all = FALSE
  )

  if (!identical(j1$shared, j2$shared) ||
      nrow(s1) != 48L ||
      nrow(m1) != 48L ||
      !identical(sort(unique(s1$rep_id)), 1:12) ||
      !identical(sort(unique(s1$period)), 1:4) ||
      !identical(sort(unique(m1$period)), 1:4) ||
      any(!(s1$selected_year %in% c("2020", "2021"))) ||
      any(!(m1$selected_year %in% c("2020", "2021"))) ||
      anyDuplicated(s1[c("rep_id", "period")]) > 0L ||
      anyDuplicated(m1[c("rep_id", "period")]) > 0L ||
      nrow(paired) != nrow(m1) ||
      any(paired$selected_year_movement != paired$selected_year_slaughter) ||
      !(
        identical(j_short$slaughter$rep_id, s1$rep_id[s1$rep_id <= 5L]) &&
        identical(j_short$slaughter$period, s1$period[s1$rep_id <= 5L]) &&
        identical(j_short$slaughter$selected_year, s1$selected_year[s1$rep_id <= 5L])
      ) ||
      !(
        identical(j_short$movement$rep_id, m1$rep_id[m1$rep_id <= 5L]) &&
        identical(j_short$movement$period, m1$period[m1$rep_id <= 5L]) &&
        identical(j_short$movement$selected_year, m1$selected_year[m1$rep_id <= 5L])
      ) ||
      !any(vapply(split(s1$selected_year, s1$period), function(z) length(unique(z)) > 1L, logical(1)))) {
    stop(
      "Internal error: joint repetition-specific historical-year bootstrap failed.",
      call. = FALSE
    )
  }

  no_overlap_failed <- tryCatch({
    joint_historical_year_sequences(
      n_years = 2L, n_rep = 2L, master_seed = 1L,
      movement_years = c("2018", "2019"),
      slaughter_years = c("2020", "2021"),
      consider_slaughter = TRUE
    )
    FALSE
  }, error = function(e) TRUE)
  if (!isTRUE(no_overlap_failed)) {
    stop(
      "Internal error: joint historical-year bootstrap did not reject non-overlapping calendars.",
      call. = FALSE
    )
  }

  movement_only <- joint_historical_year_sequences(
    n_years = 3L, n_rep = 4L, master_seed = 6789L,
    movement_years = c("2019", "2020", "2021"),
    consider_slaughter = FALSE
  )
  if (nrow(movement_only$movement) != 12L ||
      !identical(sort(unique(movement_only$movement$period)), 1:3)) {
    stop(
      "Internal error: movement-only bootstrap did not retain year 1 for baseline risk classification.",
      call. = FALSE
    )
  }

  invisible(TRUE)
}

draw_slaughter_global_performance <- function(n, params, seed_se = NULL, seed_sp = NULL) {
  if (!is.null(seed_se)) set.seed(as.integer(seed_se))
  se <- clip01(draw_distribution(
    n, params$slaughter_sens_dist,
    params$min_sens_slaughter, params$max_sens_slaughter,
    params$mean_sens_slaughter, params$slaughter_sens_kappa
  ))
  if (!is.null(seed_sp)) set.seed(as.integer(seed_sp))
  sp <- clip01(draw_distribution(
    n, params$slaughter_spec_dist,
    params$min_spec_slaughter, params$max_spec_slaughter,
    params$mean_spec_slaughter, params$slaughter_spec_kappa
  ))
  list(se = se, sp = sp)
}

# Tire une sensibilité et une spécificité pour une classe d'âge donnée.
# La famille de distribution (uniforme, beta, triangulaire) est choisie
# dans l'interface. Chaque classe possède ses propres paramètres.
# Dans le moteur, n correspond au nombre de répétitions Monte-Carlo actives:
# un seul tirage par répétition et par year est ensuite partagé par tous les troupeaux.
draw_slaughter_age_performance <- function(n, key, params, global_se = NULL, global_sp = NULL,
                                             seed_se = NULL, seed_sp = NULL) {
  se <- if (slaughter_se_by_age(params)) {
    if (!is.null(seed_se)) set.seed(as.integer(seed_se))
    clip01(draw_distribution(
      n, params$slaughter_sens_dist,
      params$slaughter_age_se_min[[key]], params$slaughter_age_se_max[[key]],
      params$slaughter_age_se_central[[key]], params$slaughter_age_se_kappa[[key]]
    ))
  } else {
    if (is.null(global_se) || length(global_se) != n) {
      stop("Internal error: missing global slaughterhouse sensitivity.", call. = FALSE)
    }
    as.numeric(global_se)
  }

  sp <- if (slaughter_sp_by_age(params)) {
    if (!is.null(seed_sp)) set.seed(as.integer(seed_sp))
    clip01(draw_distribution(
      n, params$slaughter_spec_dist,
      params$slaughter_age_sp_min[[key]], params$slaughter_age_sp_max[[key]],
      params$slaughter_age_sp_central[[key]], params$slaughter_age_sp_kappa[[key]]
    ))
  } else {
    if (is.null(global_sp) || length(global_sp) != n) {
      stop("Internal error: missing global slaughterhouse specificity.", call. = FALSE)
    }
    as.numeric(global_sp)
  }

  list(se = se, sp = sp)
}


validate_detection_state <- function(data, period, params) {
  stop_if_any <- function(condition, message) {
    condition[is.na(condition)] <- FALSE
    if (any(condition)) {
      stop(
        paste0(
          "Internal check failed in year ", period, ": ",
          message, " (", sum(condition), " row(s))."
        ),
        call. = FALSE
      )
    }
  }

  serology_method <- as.character(params$diagnostic_pathway %||% "individual")
  test_strategy <- if (identical(serology_method, "individual")) {
    as.character(params$test_strategy %||% "series")
  } else {
    "series"
  }
  classic_enabled <- classic_testing_enabled(params)

  # En exécution normale, on vérifie les invariants qui protègent directement
  # l'état et les sorties. L'audit exhaustif (toutes les identités intermédiaires)
  # reste disponible avec options(bovineSim.deep_validation = TRUE).
  if (!deep_validation_enabled()) {
    bad <- function(x) { x[is.na(x)] <- FALSE; any(x) }
    if (bad(data$total_positive_anim < 0L | data$total_positive_anim > data$herdsize))
      stop(paste0("Quick check failed in year ", period, ": infected count outside [0, herdsize]."), call. = FALSE)
    if (bad((data$total_positive_anim > 0L) != (data$herd_positive == 1L)))
      stop(paste0("Quick check failed in year ", period, ": herd_positive is inconsistent."), call. = FALSE)
    if (bad(data$sample_size < 0L | data$sample_size > data$nb_test_age_eligible))
      stop(paste0("Quick check failed in year ", period, ": sample size outside the eligible population."), call. = FALSE)
    if (bad(data$selected_for_serology & data$bulk_milk_selected))
      stop(paste0("Quick check failed in year ", period, ": simultaneous serum/bulk-milk selection."), call. = FALSE)
    if (bad(data$final_diag_pos_anim != data$final_diag_TP_anim + data$final_diag_FP_anim))
      stop(paste0("Quick check failed in year ", period, ": final positives != TP + FP."), call. = FALSE)
    if (bad(data$final_diag_TP_anim < 0L | data$final_diag_FP_anim < 0L |
            data$final_diag_TP_anim > data$positive_anim |
            data$final_diag_FP_anim > data$negative_anim))
      stop(paste0("Quick check failed in year ", period, ": final diagnostic result outside the tested sample."), call. = FALSE)
    infected_tested_fast <- data$herd_positive == 1L & data$diagnostic_tested_herd
    if (bad(infected_tested_fast & (!is.finite(data$expected_hse_herd) |
                                    data$expected_hse_herd < 0 | data$expected_hse_herd > 1)))
      stop(paste0("Quick check failed in year ", period, ": invalid diagnostic HSe."), call. = FALSE)
    if (bad(!infected_tested_fast & !is.na(data$expected_hse_herd)))
      stop(paste0("Quick check failed in year ", period, ": HSe defined outside tested infected herds."), call. = FALSE)
    if (isTRUE(params$consider_slaughter)) {
      if (bad(data$slaughter_total_used < 0L | data$slaughter_total_used > data$herdsize |
              data$infected_slaughter + data$noninfected_slaughter != data$slaughter_total_used |
              data$slaughter_TP_anim + data$slaughter_FN_anim != data$infected_slaughter |
              data$slaughter_TN_anim + data$slaughter_FP_anim != data$noninfected_slaughter |
              data$slaughter_pos_anim != data$slaughter_TP_anim + data$slaughter_FP_anim))
        stop(paste0("Quick check failed in year ", period, ": slaughterhouse identities are inconsistent."), call. = FALSE)
    }
    if (all(c("expected_hse_scenario_program", "expected_hse_slaughter", "expected_hse_whole_program") %in% names(data))) {
      diag_h <- ifelse(data$herd_positive == 1L, coalesce(data$expected_hse_scenario_program, 0), 0)
      sl_h <- ifelse(data$herd_positive == 1L & coalesce(data$slaughter_total_used, 0L) > 0L,
                     coalesce(data$expected_hse_slaughter, 0), 0)
      expected_whole <- 1 - (1 - diag_h) * (1 - sl_h)
      idx_whole <- data$herd_positive == 1L
      if (bad(idx_whole & (!is.finite(data$expected_hse_whole_program) |
                           abs(data$expected_hse_whole_program - expected_whole) > 1e-10))) {
        stop(paste0("Quick check failed in year ", period, ": whole-programme HSe formula is inconsistent."), call. = FALSE)
      }
    }
    if ("total_kill_for_new_monitoring" %in% names(data)) {
      true_detected <- data$final_diag_true_detection_herd == 1L | data$detected_slaughter_herd == 1L
      expected_kill <- ifelse(
        true_detected,
        as.integer(data$herdsize),
        ifelse(data$final_diag_pos_anim > 0L, as.integer(data$final_diag_pos_anim), 0L)
      )
      if (bad(data$total_kill_for_new_monitoring < 0L |
              data$total_kill_for_new_monitoring > data$herdsize |
              data$total_kill_for_new_monitoring != expected_kill)) {
        stop(paste0("Quick check failed in year ", period, ": surveillance/confirmation culling count is inconsistent."), call. = FALSE)
      }
    }
    return(data)
  }

  validate_integer_count_columns(
    data,
    c(
      "herdsize", "total_positive_anim", "sample_size", "positive_anim_eligible",
      "positive_anim", "negative_anim", "planned_followup_sample_size",
      "primary_sampled_animals", "primary_test_units", "primary_positive_units",
      "primary_TP_units", "primary_FP_units", "serology_primary_test_units",
      "serology_primary_positive_units", "serology_primary_TP_units", "serology_primary_FP_units",
      "pool_n", "pool_infected_n", "pool_positive_n", "pool_true_positive_n",
      "pool_false_positive_n", "animals_in_positive_pools", "infected_in_positive_pools",
      "noninfected_in_positive_pools", "bulk_milk_tested", "bulk_milk_positive",
      "bulk_milk_TP_herd", "bulk_milk_FP_herd", "risk_animals_received_prev",
      "risk_inbound_movements_prev", "risk_supplier_herds_prev", "risk_criteria_met_n",
      "test_TP_anim", "test_FN_anim", "test_TN_anim", "test_FP_anim",
      "total_test_pos_anim", "retest_sample_size", "retest_true_positive_pool",
      "retest_false_positive_pool", "retest_TP_TP_anim", "retest_TP_FN_anim",
      "retest_FP_FP_anim", "retest_FP_TN_anim", "total_retest_pos_anim",
      "final_diag_TP_anim", "final_diag_FP_anim", "final_diag_pos_anim",
      "slaughter_total_used", "infected_slaughter", "noninfected_slaughter",
      "slaughter_TP_anim", "slaughter_FN_anim", "slaughter_FP_anim",
      "slaughter_TN_anim", "slaughter_pos_anim", "detected_slaughter_anim",
      "total_kill_for_new_monitoring"
    ),
    paste0("Detection year ", period)
  )

  stop_if_any(data$total_positive_anim < 0L | data$total_positive_anim > data$herdsize,
              "total_positive_anim outside [0, herdsize].")
  stop_if_any((data$herd_positive == 0L & data$total_positive_anim > 0L) |
                (data$herd_positive == 1L & data$total_positive_anim <= 0L),
              "inconsistency between herd_positive and total_positive_anim.")
  stop_if_any(data$positive_anim_eligible < 0L |
                data$positive_anim_eligible > data$total_positive_anim |
                data$positive_anim_eligible > data$nb_test_age_eligible,
              "eligible infected cattle are inconsistent with herd state.")

  classic_eligible <- classic_herd_eligible(data, params)
  if (classic_enabled) {
    expected_group <- ((as.integer(period) - 1L) %% as.integer(params$group_divisor)) + 1L
    expected_rotation <- classic_eligible & data$group_num == expected_group
    stop_if_any(is.na(data$selected_group) | data$selected_group != expected_group,
                "selected group is inconsistent with conventional-testing rotation.")
    stop_if_any(data$selected_by_rotation != expected_rotation,
                "selected_by_rotation does not match the allowed population and annual conventional-testing group.")
  } else {
    expected_rotation <- rep(FALSE, nrow(data))
    stop_if_any(!is.na(data$selected_group),
                "a conventional-testing group is set while bulk-milk-only mode is active.")
    stop_if_any(data$selected_by_rotation,
                "a conventional-testing rotation is active in bulk-milk-only mode.")
  }

  risk_check <- compute_risk_eligibility(data, params)
  stop_if_any(data$risk_eligible_herd != risk_check$risk_eligible_herd,
              "risk-filter eligibility is inconsistent.")
  stop_if_any(data$risk_criteria_met_n != risk_check$risk_criteria_met_n,
              "number of risk criteria met is inconsistent.")

  expected_tank_rotation <- select_bulk_milk_rotation(data, period, params)
  expected_tank <- expected_tank_rotation & data$risk_eligible_herd
  stop_if_any(data$bulk_milk_selected != expected_tank,
              "bulk-milk selection is inconsistent with the rotation and risk filter.")
  stop_if_any(data$bulk_milk_selected & !data$risk_eligible_herd,
              "a bulk-milk herd does not meet the active risk filter.")
  stop_if_any(data$bulk_milk_selected & !coalesce(data$is_dairy_herd, FALSE),
              "a non-dairy herd was selected for bulk-milk testing.")
  stop_if_any(data$bulk_milk_selected & data$selected_for_serology,
              "the same herd was selected simultaneously for bulk-milk and conventional testing.")
  stop_if_any(!classic_enabled & data$selected_for_serology,
              "conventional testing is recorded while bulk-milk-only mode is active.")

  combined_mode <- isTRUE(params$enable_bulk_milk) &&
    identical(resolve_bulk_milk_program_mode(params), "combined")
  stop_if_any(combined_mode & coalesce(data$is_dairy_herd, FALSE) & data$selected_for_serology,
              "a dairy herd is subjected to conventional testing in combined mode.")

  expected_serology <- expected_rotation & data$risk_eligible_herd & !data$bulk_milk_selected
  stop_if_any(data$selected_for_serology != expected_serology,
              "conventional-testing selection is inconsistent with the selected mode, allowed population, rotation, risk filter, and bulk-milk exclusion.")
  stop_if_any(data$selected_for_test != (data$selected_for_serology | data$bulk_milk_selected),
              "overall diagnostic selection is inconsistent.")

  stop_if_any(!data$selected_for_serology & data$sample_size != 0L,
              "cattle are sampled for conventional testing in a herd that was not selected.")
  stop_if_any(data$sample_size < 0L | data$sample_size > data$nb_test_age_eligible,
              "number of sampled cattle is outside the eligible population.")
  stop_if_any(data$positive_anim < 0L | data$negative_anim < 0L,
              "infected/non-infected composition contains negative counts.")

  serum_idx <- data$selected_for_serology
  tank_idx <- data$bulk_milk_selected
  none_idx <- !serum_idx & !tank_idx

  stop_if_any(none_idx & data$diagnostic_tested_herd,
              "a herd not assigned to a programme is marked as tested.")
  stop_if_any(serum_idx & data$diagnostic_tested_herd != (data$sample_size > 0L),
              "effective tested status is inconsistent for the conventional programme.")
  stop_if_any(tank_idx & !data$diagnostic_tested_herd,
              "a herd selected for bulk-milk testing is not marked as tested.")

  if (identical(serology_method, "individual")) {
    stop_if_any(serum_idx & data$primary_sampled_animals != data$sample_size,
                "individual programme: sampled cattle != sample_size.")
    stop_if_any(serum_idx & data$primary_test_units != data$sample_size,
                "individual programme: primary test units != cattle tested.")
    stop_if_any(serum_idx & data$positive_anim + data$negative_anim != data$sample_size,
                "individual programme: infected + non-infected != cattle tested.")
    stop_if_any(serum_idx & data$test_TP_anim + data$test_FN_anim != data$positive_anim,
                "individual programme: TP + FN Test 1 != infected cattle tested.")
    stop_if_any(serum_idx & data$test_TN_anim + data$test_FP_anim != data$negative_anim,
                "individual programme: TN + FP Test 1 != non-infected cattle tested.")
    stop_if_any(serum_idx & data$total_test_pos_anim != data$test_TP_anim + data$test_FP_anim,
                "individual programme: Test 1 positives != TP + FP.")
    stop_if_any(serum_idx & data$primary_positive_units != data$total_test_pos_anim,
                "individual programme: primary positives are inconsistent.")
    stop_if_any(serum_idx & data$primary_TP_units != data$test_TP_anim |
                  serum_idx & data$primary_FP_units != data$test_FP_anim,
                "individual programme: primary TP/FP classification is inconsistent.")

    if (identical(test_strategy, "parallel")) {
      stop_if_any(serum_idx & data$retest_sample_size != data$sample_size,
                  "in parallel testing, Test 2 must be applied to the same sample.")
      stop_if_any(serum_idx & data$retest_true_positive_pool != data$positive_anim |
                    serum_idx & data$retest_false_positive_pool != data$negative_anim,
                  "in parallel testing, Test 2 composition is inconsistent.")
    } else {
      stop_if_any(serum_idx & data$retest_sample_size != data$total_test_pos_anim,
                  "in serial testing, only Test 1 positives should proceed to Test 2.")
      stop_if_any(serum_idx & data$retest_true_positive_pool != data$test_TP_anim |
                    serum_idx & data$retest_false_positive_pool != data$test_FP_anim,
                  "in serial testing, Test 2 composition does not match Test 1 positives.")
    }
  } else {
    stop_if_any(serum_idx & data$primary_sampled_animals != data$sample_size,
                "pooling: sampled cattle != sample_size.")
    stop_if_any(serum_idx & data$pool_n != data$primary_test_units,
                "pooling: number of pools != primary units tested.")
    expected_pool_n <- ifelse(
      serum_idx & data$sample_size > 0L,
      as.integer(ceiling(data$sample_size / as.integer(params$sample_pool_size))),
      0L
    )
    stop_if_any(serum_idx & data$pool_n != expected_pool_n,
                "pooling: number of pools is inconsistent with sample_size and maximum pool size.")
    stop_if_any(serum_idx & data$pool_positive_n != data$primary_positive_units |
                  serum_idx & data$pool_true_positive_n != data$primary_TP_units |
                  serum_idx & data$pool_false_positive_n != data$primary_FP_units,
                "pooling: pool classification is inconsistent.")
    stop_if_any(serum_idx & data$pool_true_positive_n + data$pool_false_positive_n != data$pool_positive_n,
                "pooling: positive pools != TP + FP.")
    stop_if_any(serum_idx & data$animals_in_positive_pools !=
                  data$infected_in_positive_pools + data$noninfected_in_positive_pools,
                "pooling: composition of positive pools is inconsistent.")
    stop_if_any(serum_idx & data$animals_in_positive_pools > data$sample_size,
                "pooling: more cattle in positive pools than cattle sampled.")
    stop_if_any(serum_idx & data$retest_sample_size != data$animals_in_positive_pools |
                  serum_idx & data$retest_true_positive_pool != data$infected_in_positive_pools |
                  serum_idx & data$retest_false_positive_pool != data$noninfected_in_positive_pools,
                "pooling: Test 2 does not correspond exactly to cattle in positive pools.")
  }

  stop_if_any(serum_idx & data$serology_primary_test_units != data$primary_test_units,
              "primary conventional-testing units are recorded incorrectly.")
  stop_if_any(serum_idx & data$serology_primary_positive_units != data$primary_positive_units |
                serum_idx & data$serology_primary_TP_units != data$primary_TP_units |
                serum_idx & data$serology_primary_FP_units != data$primary_FP_units,
              "primary conventional-testing results are recorded incorrectly.")
  stop_if_any(!serum_idx & (data$serology_primary_test_units != 0L |
                             data$serology_primary_positive_units != 0L |
                             data$serology_primary_TP_units != 0L |
                             data$serology_primary_FP_units != 0L),
              "conventional-testing units are recorded outside the conventional programme.")

  # Programme lait de tank : une seule analyse de tank par troupeau sélectionné,
  # puis Individual Test 2 uniquement si le tank est positif.
  stop_if_any(tank_idx & data$bulk_milk_tested != 1L,
              "bulk milk: each selected herd must have exactly one bulk-milk sample tested.")
  stop_if_any(!tank_idx & data$bulk_milk_tested != 0L,
              "bulk-milk testing is recorded outside selected herds.")
  stop_if_any(tank_idx & data$primary_sampled_animals != 0L,
              "bulk milk: no cattle should be individually tested at the primary step.")
  stop_if_any(tank_idx & data$primary_test_units != 1L,
              "bulk milk: one primary test is expected per selected herd.")
  stop_if_any(tank_idx & data$bulk_milk_positive != data$primary_positive_units |
                tank_idx & data$bulk_milk_TP_herd != data$primary_TP_units |
                tank_idx & data$bulk_milk_FP_herd != data$primary_FP_units,
              "bulk milk: primary results are inconsistent.")
  stop_if_any(tank_idx & data$bulk_milk_TP_herd + data$bulk_milk_FP_herd != data$bulk_milk_positive,
              "bulk milk: positives != TP + FP.")
  stop_if_any(tank_idx & data$planned_followup_sample_size > data$nb_test_age_eligible,
              "bulk milk: planned individual follow-up exceeds eligible cattle.")
  stop_if_any(tank_idx & data$retest_sample_size != ifelse(data$bulk_milk_positive == 1L,
                                                            data$planned_followup_sample_size, 0L),
              "bulk milk: individual Test 2 is inconsistent with the bulk-milk result.")
  stop_if_any(tank_idx & data$retest_true_positive_pool + data$retest_false_positive_pool != data$retest_sample_size,
              "bulk milk: individual follow-up composition is inconsistent.")

  # Identités communes du Test 2 et du résultat final.
  stop_if_any(data$retest_TP_TP_anim + data$retest_TP_FN_anim != data$retest_true_positive_pool,
              "Test 2: TP + FN != infected cattle tested.")
  stop_if_any(data$retest_FP_FP_anim + data$retest_FP_TN_anim != data$retest_false_positive_pool,
              "Test 2: FP + TN != non-infected cattle tested.")
  stop_if_any(data$total_retest_pos_anim != data$retest_TP_TP_anim + data$retest_FP_FP_anim,
              "Test 2: positives != TP + FP.")
  stop_if_any(data$retest_trp_pos != as.integer(data$total_retest_pos_anim > 0L),
              "Test 2: positive-herd status is inconsistent.")
  stop_if_any(data$test2_TP_herd + data$test2_FP_herd != data$retest_trp_pos,
              "Test 2: positive herds != TP + FP.")

  stop_if_any(data$test_pos_herd != as.integer(data$primary_positive_units > 0L),
              "primary herd result is inconsistent with positive units.")
  stop_if_any(data$test_TP_herd + data$test_FP_herd != data$test_pos_herd,
              "primary herd result: positives != TP + FP.")

  if (identical(serology_method, "individual") && identical(test_strategy, "parallel")) {
    par_idx <- serum_idx
    stop_if_any(par_idx & data$final_diag_pos_anim < data$total_test_pos_anim |
                  par_idx & data$final_diag_pos_anim < data$total_retest_pos_anim,
                "in parallel testing, the final result cannot contain fewer positives than either test.")
  }
  sequential_idx <- !((serum_idx) & identical(serology_method, "individual") & identical(test_strategy, "parallel"))
  stop_if_any(sequential_idx & data$final_diag_TP_anim != data$retest_TP_TP_anim |
                sequential_idx & data$final_diag_FP_anim != data$retest_FP_FP_anim,
              "in sequential pathways, the final result must be the individual Test 2 result.")

  stop_if_any(data$final_diag_pos_anim != data$final_diag_TP_anim + data$final_diag_FP_anim,
              "final animal result: positives != TP + FP.")
  stop_if_any(data$final_diag_pos_herd != as.integer(data$final_diag_pos_anim > 0L),
              "final positive-herd status is inconsistent.")
  stop_if_any(data$final_diag_TP_herd != as.integer(data$final_diag_pos_herd == 1L & data$herd_positive == 1L),
              "final herd TP classification is inconsistent.")
  stop_if_any(data$final_diag_FP_herd != as.integer(data$final_diag_pos_herd == 1L & data$herd_positive == 0L),
              "final herd FP classification is inconsistent.")
  stop_if_any(data$final_diag_true_detection_herd != as.integer(data$final_diag_TP_anim > 0L),
              "final true detection is inconsistent with animal TPs.")
  stop_if_any(data$final_diag_TP_anim > data$positive_anim |
                data$final_diag_FP_anim > data$negative_anim,
              "final results exceed cattle actually subjected to individual diagnosis.")

  infected_tested <- data$herd_positive == 1L & data$diagnostic_tested_herd
  stop_if_any(infected_tested & (!is.finite(data$expected_hse_herd) |
                                   data$expected_hse_herd < 0 | data$expected_hse_herd > 1),
              "expected HSe is non-finite or outside [0,1].")
  stop_if_any(!infected_tested & !is.na(data$expected_hse_herd),
              "expected HSe is defined outside infected herds that were actually tested.")
  stop_if_any(infected_tested & data$positive_anim_eligible == 0L &
                abs(data$expected_hse_herd) > 1e-12,
              "expected HSe is non-zero although no infected cattle are eligible for individual follow-up.")

  stop_if_any(data$total_kill_for_new_monitoring < 0L |
                data$total_kill_for_new_monitoring > data$herdsize,
              "number of cattle culled for confirmation is outside [0, herdsize].")
  stop_if_any(data$retest_trp_TP_TP == 1L & data$total_kill_for_new_monitoring != data$herdsize,
              "a herd with confirmed infection is not counted as fully culled.")
  stop_if_any(data$final_diag_true_detection_herd == 0L &
                data$detected_slaughter_herd == 0L &
                data$final_diag_pos_anim > 0L &
                data$total_kill_for_new_monitoring != data$final_diag_pos_anim,
              "not all unconfirmed reactor cattle are counted as culled.")

  if ("expected_hse_slaughter" %in% names(data)) {
    idx_sl_hse <- data$herd_positive == 1L & data$slaughter_total_used > 0L & !is.na(data$expected_hse_slaughter)
    stop_if_any(idx_sl_hse & (data$expected_hse_slaughter < 0 | data$expected_hse_slaughter > 1),
                "expected slaughterhouse HSe is outside [0,1].")
  }
  if ("expected_hse_whole_program" %in% names(data)) {
    idx_prog <- data$herd_positive == 1L & !is.na(data$expected_hse_whole_program)
    stop_if_any(idx_prog & (data$expected_hse_whole_program < 0 | data$expected_hse_whole_program > 1),
                "whole-programme HSe is outside [0,1].")
  }
  if (all(c("expected_hse_scenario_program", "expected_hse_slaughter", "expected_hse_whole_program") %in% names(data))) {
    diag_h <- coalesce(data$expected_hse_scenario_program, 0)
    sl_h <- ifelse(data$slaughter_total_used > 0L, coalesce(data$expected_hse_slaughter, 0), 0)
    idx <- data$herd_positive == 1L & !is.na(data$expected_hse_whole_program)
    stop_if_any(idx & (data$expected_hse_whole_program + 1e-12 < diag_h |
                       data$expected_hse_whole_program + 1e-12 < sl_h),
                "whole-programme HSe is lower than one of its component pathways.")
  }
  if ("program_true_detection_herd" %in% names(data)) {
    stop_if_any(data$program_true_detection_herd != as.integer(
      data$final_diag_true_detection_herd == 1L | data$detected_slaughter_herd == 1L
    ), "whole-programme true detection is inconsistent with the union of its pathways.")
  }
  if (all(c("expected_hse_scenario_program", "expected_hse_slaughter", "expected_hse_whole_program") %in% names(data))) {
    diag_h <- ifelse(data$herd_positive == 1L, coalesce(data$expected_hse_scenario_program, 0), 0)
    sl_h <- ifelse(data$herd_positive == 1L & coalesce(data$slaughter_total_used, 0L) > 0L,
                   coalesce(data$expected_hse_slaughter, 0), 0)
    expected_whole <- 1 - (1 - diag_h) * (1 - sl_h)
    stop_if_any(
      data$herd_positive == 1L &
        (!is.finite(data$expected_hse_whole_program) |
           abs(data$expected_hse_whole_program - expected_whole) > 1e-10),
      "whole-programme expected HSe does not equal 1-(1-HSe_diagnostic)*(1-HSe_slaughterhouse)."
    )
  }
  if ("total_kill_for_new_monitoring" %in% names(data)) {
    true_detected <- data$final_diag_true_detection_herd == 1L | data$detected_slaughter_herd == 1L
    expected_kill <- ifelse(
      true_detected,
      as.integer(data$herdsize),
      ifelse(data$final_diag_pos_anim > 0L, as.integer(data$final_diag_pos_anim), 0L)
    )
    stop_if_any(
      data$total_kill_for_new_monitoring < 0L |
        data$total_kill_for_new_monitoring > data$herdsize |
        data$total_kill_for_new_monitoring != expected_kill,
      "surveillance/confirmation culling count is inconsistent."
    )
  }

  if (isTRUE(params$consider_slaughter)) {
    stop_if_any(data$slaughter_total_used < 0L | data$slaughter_total_used > data$herdsize,
                "number of cattle used in slaughterhouse surveillance is outside [0, herdsize].")
    stop_if_any(data$infected_slaughter + data$noninfected_slaughter != data$slaughter_total_used,
                "infected + non-infected at slaughterhouse != total used.")
    stop_if_any(data$slaughter_TP_anim + data$slaughter_FN_anim != data$infected_slaughter,
                "TP + FN at slaughterhouse != infected cattle slaughtered.")
    stop_if_any(data$slaughter_TN_anim + data$slaughter_FP_anim != data$noninfected_slaughter,
                "TN + FP at slaughterhouse != non-infected cattle slaughtered.")
    stop_if_any(data$slaughter_pos_anim != data$slaughter_TP_anim + data$slaughter_FP_anim,
                "observed slaughterhouse positives != TP + FP.")
    stop_if_any(data$slaughter_pos_herd != as.integer(data$slaughter_pos_anim > 0L),
                "positive slaughterhouse status is inconsistent.")
    stop_if_any(data$detected_slaughter_anim != data$slaughter_TP_anim,
                "detected_slaughter_anim must match animal TPs.")
    stop_if_any(data$detected_slaughter_herd != as.integer(data$slaughter_TP_anim > 0L),
                "slaughterhouse true detection is inconsistent.")
    stop_if_any(data$slaughter_TP_herd + data$slaughter_FP_herd != data$slaughter_pos_herd,
                "slaughterhouse: positive herds != TP + FP.")
    stop_if_any((data$detected_slaughter_herd == 1L | data$retest_trp_TP_TP == 1L) &
                  data$total_kill_for_new_monitoring != data$herdsize,
                "a confirmed infected herd is not counted as fully culled.")

    if (slaughter_any_by_age(params)) {
      used_sum <- rowSums(data[, paste0("slaughter_used_", SLAUGHTER_AGE_KEYS), drop = FALSE], na.rm = TRUE)
      inf_sl_sum <- rowSums(data[, paste0("infected_slaughter_", SLAUGHTER_AGE_KEYS), drop = FALSE], na.rm = TRUE)
      tp_sum <- rowSums(data[, paste0("slaughter_TP_", SLAUGHTER_AGE_KEYS), drop = FALSE], na.rm = TRUE)
      fn_sum <- rowSums(data[, paste0("slaughter_FN_", SLAUGHTER_AGE_KEYS), drop = FALSE], na.rm = TRUE)
      fp_sum <- rowSums(data[, paste0("slaughter_FP_", SLAUGHTER_AGE_KEYS), drop = FALSE], na.rm = TRUE)
      tn_sum <- rowSums(data[, paste0("slaughter_TN_", SLAUGHTER_AGE_KEYS), drop = FALSE], na.rm = TRUE)
      stop_if_any(used_sum != data$slaughter_total_used, "sum of slaughterhouse counts by age != slaughterhouse total.")
      stop_if_any(inf_sl_sum != data$infected_slaughter, "sum of infected cattle slaughtered by age != total infected cattle at slaughterhouse.")
      stop_if_any(tp_sum != data$slaughter_TP_anim | fn_sum != data$slaughter_FN_anim |
                    fp_sum != data$slaughter_FP_anim | tn_sum != data$slaughter_TN_anim,
                  "sum of TP/FN/FP/TN by age != slaughterhouse aggregates.")
    }
  }
  data
}

apply_slaughter_surveillance <- function(data, period, params) {
  # L'year historique d'abattoir sélectionnée représente un flux annuel de surveillance; les animaux
  # examinés ne sont pas soustraits de herdsize sauf lorsqu'une vraie détection
  # entraîne l'élimination du troupeau dans la transition suivante.
  n_rows <- nrow(data)

  # Slaughter output columns are already zero/NA in the clean annual table.
  # Keep only values that genuinely depend on the diagnostic results of this year.
  data$expected_hse_scenario_program <- ifelse(
    data$herd_positive == 1L,
    ifelse(data$diagnostic_tested_herd, dplyr::coalesce(data$expected_hse_herd, 0), 0),
    NA_real_
  )
  data$expected_hse_whole_program <- NA_real_

  if (!isTRUE(params$consider_slaughter)) {
    data$doublepos <- as.integer(data$retest_trp_TP_TP == 1 & data$detected_slaughter_herd == 1)
    data$expected_hse_whole_program <- data$expected_hse_scenario_program
    data$program_true_detection_herd <- as.integer(data$final_diag_true_detection_herd == 1L)
    validated <- validate_detection_state(data, period, params)
    attr(validated, "slaughter_performance_log") <- empty_realized_performance_log()
    return(validated)
  }

  # Laboratory performance varies genuinely by simulated year and repetition,
  # but Se, Sp, sample composition and test outcomes use separate reproducible
  # sub-streams. Changing only specificity must not change which infected cattle
  # happen to be sampled, and a deterministic-vs-stochastic choice for one
  # performance parameter must not shift another parameter's random stream.
  use_age <- slaughter_any_by_age(params)
  se_by_age <- slaughter_se_by_age(params)
  sp_by_age <- slaughter_sp_by_age(params)

  rep_levels <- sort(unique(as.integer(data$rep_id)))
  rep_idx <- match(as.integer(data$rep_id), rep_levels)
  n_rep_active <- length(rep_levels)
  slaughter_performance_log <- empty_realized_performance_log()

  if (!use_age) {
    global_perf_rep <- draw_slaughter_global_performance(
      n_rep_active, params,
      seed_se = core_seed(params$master_seed, 1L, period, 2101L),
      seed_sp = core_seed(params$master_seed, 1L, period, 2102L)
    )
    global_se <- global_perf_rep$se[rep_idx]
    global_sp <- global_perf_rep$sp[rep_idx]

    slaughter_performance_log <- tibble::tibble(
      period = as.integer(period),
      rep_id = rep_levels,
      component = "Slaughterhouse",
      age_class = "global",
      sensitivity = as.numeric(global_perf_rep$se),
      specificity = as.numeric(global_perf_rep$sp)
    )

    k <- pmin(
      pmax(0L, as.integer(data$slaughter_total_corrected)),
      pmax(0L, as.integer(data$herdsize))
    )
    set.seed(core_seed(params$master_seed, 1L, period, 2201L))
    infected <- rhyper_vec(
      n_rows,
      pmax(0L, as.integer(data$total_positive_anim)),
      pmax(0L, as.integer(data$herdsize - data$total_positive_anim)),
      k
    )
    noninfected <- pmax(0L, k - infected)
    data$expected_hse_slaughter <- NA_real_
    slaughter_hse_idx <- which(data$herd_positive == 1L & k > 0L)
    if (length(slaughter_hse_idx) > 0L) {
      data$expected_hse_slaughter[slaughter_hse_idx] <- expected_herd_sensitivity(
        data$herdsize[slaughter_hse_idx],
        data$total_positive_anim[slaughter_hse_idx],
        k[slaughter_hse_idx],
        global_se[slaughter_hse_idx]
      )
    }

    set.seed(core_seed(params$master_seed, 1L, period, 2301L))
    tp <- rbinom(n_rows, size = infected, prob = global_se)
    fn <- infected - tp
    tn <- rbinom(n_rows, size = noninfected, prob = global_sp)
    fp <- noninfected - tn

    data$slaughter_total_used <- k
    data$infected_slaughter <- infected
    data$noninfected_slaughter <- noninfected
    data$slaughter_TP_anim <- tp
    data$slaughter_FN_anim <- fn
    data$slaughter_FP_anim <- fp
    data$slaughter_TN_anim <- tn
  } else {
    # Une performance peut être global tandis que l'autre dépend de l'âge.
    # Dans ce cas la value global est tirée une seule fois par répétition/year
    # puis réutilisée dans les quatre groupes.
    global_se_rep <- if (!se_by_age) {
      set.seed(core_seed(params$master_seed, 1L, period, 2101L))
      clip01(draw_distribution(
        n_rep_active, params$slaughter_sens_dist,
        params$min_sens_slaughter, params$max_sens_slaughter,
        params$mean_sens_slaughter, params$slaughter_sens_kappa
      ))
    } else NULL

    global_sp_rep <- if (!sp_by_age) {
      set.seed(core_seed(params$master_seed, 1L, period, 2102L))
      clip01(draw_distribution(
        n_rep_active, params$slaughter_spec_dist,
        params$min_spec_slaughter, params$max_spec_slaughter,
        params$mean_spec_slaughter, params$slaughter_spec_kappa
      ))
    } else NULL

    p_no_slaughter_detection <- rep(1, n_rows)
    missing_latent <- setdiff(SLAUGHTER_LATENT_INF_COLS, names(data))
    if (length(missing_latent) > 0L) {
      stop(
        paste0("Internal error: infected age distribution is missing: ", paste(missing_latent, collapse = ", "), "."),
        call. = FALSE
      )
    }

    for (key_idx in seq_along(SLAUGHTER_AGE_KEYS)) {
      key <- SLAUGHTER_AGE_KEYS[[key_idx]]
      pop <- pmax(0L, as.integer(data[[paste0("population_", key)]]))
      k <- pmin(
        pmax(0L, as.integer(data[[paste0("slaughter_", key)]])),
        pop
      )
      infected_cat <- pmin(
        pmax(0L, as.integer(data[[paste0("infected_age_", key)]])),
        pop
      )
      set.seed(core_seed(params$master_seed, 1L, period, 2201L + as.integer(key_idx)))
      infected <- rhyper_vec(n_rows, infected_cat, pmax(0L, pop - infected_cat), k)
      noninfected <- pmax(0L, k - infected)

      age_perf_rep <- draw_slaughter_age_performance(
        n_rep_active, key, params,
        global_se = global_se_rep,
        global_sp = global_sp_rep,
        seed_se = core_seed(params$master_seed, 1L, period, 2120L + as.integer(key_idx)),
        seed_sp = core_seed(params$master_seed, 1L, period, 2130L + as.integer(key_idx))
      )
      # Reset to a dedicated outcome stream after performance draws so laboratory
      # distribution choices cannot alter the random slaughter sample itself.
      set.seed(core_seed(params$master_seed, 1L, period, 2300L + as.integer(key_idx)))
      slaughter_performance_log <- dplyr::bind_rows(
        slaughter_performance_log,
        tibble::tibble(
          period = as.integer(period),
          rep_id = rep_levels,
          component = "Slaughterhouse",
          age_class = as.character(key),
          sensitivity = as.numeric(age_perf_rep$se),
          specificity = as.numeric(age_perf_rep$sp)
        )
      )

      se <- age_perf_rep$se[rep_idx]
      sp <- age_perf_rep$sp[rep_idx]
      hse_group <- numeric(n_rows)
      hse_group_idx <- which(data$herd_positive == 1L & infected_cat > 0L & k > 0L)
      if (length(hse_group_idx) > 0L) {
        hse_group[hse_group_idx] <- expected_herd_sensitivity(
          pop[hse_group_idx], infected_cat[hse_group_idx], k[hse_group_idx], se[hse_group_idx]
        )
        hse_group[!is.finite(hse_group)] <- 0
      }
      p_no_slaughter_detection <- p_no_slaughter_detection * (1 - hse_group)
      tp <- rbinom(n_rows, size = infected, prob = se)
      fn <- infected - tp
      tn <- rbinom(n_rows, size = noninfected, prob = sp)
      fp <- noninfected - tn

      data[[paste0("slaughter_used_", key)]] <- k
      data[[paste0("infected_slaughter_", key)]] <- infected
      data[[paste0("slaughter_TP_", key)]] <- tp
      data[[paste0("slaughter_FN_", key)]] <- fn
      data[[paste0("slaughter_FP_", key)]] <- fp
      data[[paste0("slaughter_TN_", key)]] <- tn

      data$slaughter_total_used <- data$slaughter_total_used + k
      data$infected_slaughter <- data$infected_slaughter + infected
      data$noninfected_slaughter <- data$noninfected_slaughter + noninfected
      data$slaughter_TP_anim <- data$slaughter_TP_anim + tp
      data$slaughter_FN_anim <- data$slaughter_FN_anim + fn
      data$slaughter_FP_anim <- data$slaughter_FP_anim + fp
      data$slaughter_TN_anim <- data$slaughter_TN_anim + tn
    }
    data$expected_hse_slaughter <- ifelse(
      data$herd_positive == 1L & data$slaughter_total_used > 0L,
      clip01(1 - p_no_slaughter_detection),
      NA_real_
    )
  }

  data$slaughter_pos_anim <- data$slaughter_TP_anim + data$slaughter_FP_anim
  data$slaughter_pos_herd <- as.integer(data$slaughter_pos_anim > 0L)
  data$detected_slaughter_anim <- data$slaughter_TP_anim
  data$detected_slaughter_herd <- as.integer(data$slaughter_TP_anim > 0L)

  data$slaughter_TP_herd <- as.integer(data$herd_positive == 1L & data$slaughter_pos_herd == 1L)
  data$slaughter_FP_herd <- as.integer(data$herd_positive == 0L & data$slaughter_pos_herd == 1L)

  data$total_kill_for_new_monitoring <- ifelse(
    data$detected_slaughter_herd == 1L | data$retest_trp_TP_TP == 1L,
    as.integer(data$herdsize),
    as.integer(data$total_kill_for_new_monitoring)
  )

  data$doublepos <- as.integer(data$retest_trp_TP_TP == 1L & data$detected_slaughter_herd == 1L)

  diag_hse <- ifelse(data$herd_positive == 1L, dplyr::coalesce(data$expected_hse_scenario_program, 0), 0)
  slaughter_hse <- ifelse(data$herd_positive == 1L & data$slaughter_total_used > 0L,
                          dplyr::coalesce(data$expected_hse_slaughter, 0), 0)
  data$expected_hse_whole_program <- ifelse(
    data$herd_positive == 1L,
    clip01(1 - (1 - diag_hse) * (1 - slaughter_hse)),
    NA_real_
  )
  data$program_true_detection_herd <- as.integer(
    data$final_diag_true_detection_herd == 1L | data$detected_slaughter_herd == 1L
  )

  validated <- validate_detection_state(data, period, params)
  attr(validated, "slaughter_performance_log") <- slaughter_performance_log
  validated
}

# ============================================================================
# VERIFIED SLAUGHTERHOUSE FAST PATH — Candidate A only
# User-side differential validation: 5,440 exact output + RNG cases passed.
# Candidate B is intentionally NOT integrated.
# ============================================================================
.slaughter_single_rep_id <- function(data) {
  ids <- unique(as.integer(data$rep_id))
  ids <- ids[!is.na(ids)]
  if (length(ids) == 1L) ids[[1L]] else NA_integer_
}

apply_slaughter_surveillance_one_rep_candidate <- function(data, period, params) {
  rep_id_value <- .slaughter_single_rep_id(data)
  if (is.na(rep_id_value)) {
    return(apply_slaughter_surveillance(data, period, params))
  }

  n_rows <- nrow(data)

  data$expected_hse_scenario_program <- ifelse(
    data$herd_positive == 1L,
    ifelse(data$diagnostic_tested_herd, dplyr::coalesce(data$expected_hse_herd, 0), 0),
    NA_real_
  )
  data$expected_hse_whole_program <- NA_real_

  if (!isTRUE(params$consider_slaughter)) {
    data$doublepos <- as.integer(data$retest_trp_TP_TP == 1 & data$detected_slaughter_herd == 1)
    data$expected_hse_whole_program <- data$expected_hse_scenario_program
    data$program_true_detection_herd <- as.integer(data$final_diag_true_detection_herd == 1L)
    validated <- validate_detection_state(data, period, params)
    attr(validated, "slaughter_performance_log") <- empty_realized_performance_log()
    return(validated)
  }

  use_age <- slaughter_any_by_age(params)
  se_by_age <- slaughter_se_by_age(params)
  sp_by_age <- slaughter_sp_by_age(params)

  slaughter_performance_log <- empty_realized_performance_log()

  if (!use_age) {
    global_perf_rep <- draw_slaughter_global_performance(
      1L, params,
      seed_se = core_seed(params$master_seed, 1L, period, 2101L),
      seed_sp = core_seed(params$master_seed, 1L, period, 2102L)
    )
    global_se <- rep.int(as.numeric(global_perf_rep$se[[1L]]), n_rows)
    global_sp <- rep.int(as.numeric(global_perf_rep$sp[[1L]]), n_rows)

    slaughter_performance_log <- tibble::tibble(
      period = as.integer(period),
      rep_id = as.integer(rep_id_value),
      component = "Slaughterhouse",
      age_class = "global",
      sensitivity = as.numeric(global_perf_rep$se),
      specificity = as.numeric(global_perf_rep$sp)
    )

    k <- pmin(
      pmax(0L, as.integer(data$slaughter_total_corrected)),
      pmax(0L, as.integer(data$herdsize))
    )
    set.seed(core_seed(params$master_seed, 1L, period, 2201L))
    infected <- rhyper_vec(
      n_rows,
      pmax(0L, as.integer(data$total_positive_anim)),
      pmax(0L, as.integer(data$herdsize - data$total_positive_anim)),
      k
    )
    noninfected <- pmax(0L, k - infected)
    data$expected_hse_slaughter <- NA_real_
    slaughter_hse_idx <- which(data$herd_positive == 1L & k > 0L)
    if (length(slaughter_hse_idx) > 0L) {
      data$expected_hse_slaughter[slaughter_hse_idx] <- expected_herd_sensitivity(
        data$herdsize[slaughter_hse_idx],
        data$total_positive_anim[slaughter_hse_idx],
        k[slaughter_hse_idx],
        global_se[slaughter_hse_idx]
      )
    }

    set.seed(core_seed(params$master_seed, 1L, period, 2301L))
    tp <- stats::rbinom(n_rows, size = infected, prob = global_se)
    fn <- infected - tp
    tn <- stats::rbinom(n_rows, size = noninfected, prob = global_sp)
    fp <- noninfected - tn

    data$slaughter_total_used <- k
    data$infected_slaughter <- infected
    data$noninfected_slaughter <- noninfected
    data$slaughter_TP_anim <- tp
    data$slaughter_FN_anim <- fn
    data$slaughter_FP_anim <- fp
    data$slaughter_TN_anim <- tn
  } else {
    global_se_rep <- if (!se_by_age) {
      set.seed(core_seed(params$master_seed, 1L, period, 2101L))
      clip01(draw_distribution(
        1L, params$slaughter_sens_dist,
        params$min_sens_slaughter, params$max_sens_slaughter,
        params$mean_sens_slaughter, params$slaughter_sens_kappa
      ))
    } else NULL

    global_sp_rep <- if (!sp_by_age) {
      set.seed(core_seed(params$master_seed, 1L, period, 2102L))
      clip01(draw_distribution(
        1L, params$slaughter_spec_dist,
        params$min_spec_slaughter, params$max_spec_slaughter,
        params$mean_spec_slaughter, params$slaughter_spec_kappa
      ))
    } else NULL

    p_no_slaughter_detection <- rep(1, n_rows)
    missing_latent <- setdiff(SLAUGHTER_LATENT_INF_COLS, names(data))
    if (length(missing_latent) > 0L) {
      stop(
        paste0("Internal error: infected age distribution is missing: ", paste(missing_latent, collapse = ", "), "."),
        call. = FALSE
      )
    }

    for (key_idx in seq_along(SLAUGHTER_AGE_KEYS)) {
      key <- SLAUGHTER_AGE_KEYS[[key_idx]]
      pop <- pmax(0L, as.integer(data[[paste0("population_", key)]]))
      k <- pmin(
        pmax(0L, as.integer(data[[paste0("slaughter_", key)]])),
        pop
      )
      infected_cat <- pmin(
        pmax(0L, as.integer(data[[paste0("infected_age_", key)]])),
        pop
      )
      set.seed(core_seed(params$master_seed, 1L, period, 2201L + as.integer(key_idx)))
      infected <- rhyper_vec(n_rows, infected_cat, pmax(0L, pop - infected_cat), k)
      noninfected <- pmax(0L, k - infected)

      age_perf_rep <- draw_slaughter_age_performance(
        1L, key, params,
        global_se = global_se_rep,
        global_sp = global_sp_rep,
        seed_se = core_seed(params$master_seed, 1L, period, 2120L + as.integer(key_idx)),
        seed_sp = core_seed(params$master_seed, 1L, period, 2130L + as.integer(key_idx))
      )
      set.seed(core_seed(params$master_seed, 1L, period, 2300L + as.integer(key_idx)))
      slaughter_performance_log <- dplyr::bind_rows(
        slaughter_performance_log,
        tibble::tibble(
          period = as.integer(period),
          rep_id = as.integer(rep_id_value),
          component = "Slaughterhouse",
          age_class = as.character(key),
          sensitivity = as.numeric(age_perf_rep$se),
          specificity = as.numeric(age_perf_rep$sp)
        )
      )

      se <- rep.int(as.numeric(age_perf_rep$se[[1L]]), n_rows)
      sp <- rep.int(as.numeric(age_perf_rep$sp[[1L]]), n_rows)
      hse_group <- numeric(n_rows)
      hse_group_idx <- which(data$herd_positive == 1L & infected_cat > 0L & k > 0L)
      if (length(hse_group_idx) > 0L) {
        hse_group[hse_group_idx] <- expected_herd_sensitivity(
          pop[hse_group_idx], infected_cat[hse_group_idx], k[hse_group_idx], se[hse_group_idx]
        )
        hse_group[!is.finite(hse_group)] <- 0
      }
      p_no_slaughter_detection <- p_no_slaughter_detection * (1 - hse_group)
      tp <- stats::rbinom(n_rows, size = infected, prob = se)
      fn <- infected - tp
      tn <- stats::rbinom(n_rows, size = noninfected, prob = sp)
      fp <- noninfected - tn

      data[[paste0("slaughter_used_", key)]] <- k
      data[[paste0("infected_slaughter_", key)]] <- infected
      data[[paste0("slaughter_TP_", key)]] <- tp
      data[[paste0("slaughter_FN_", key)]] <- fn
      data[[paste0("slaughter_FP_", key)]] <- fp
      data[[paste0("slaughter_TN_", key)]] <- tn

      data$slaughter_total_used <- data$slaughter_total_used + k
      data$infected_slaughter <- data$infected_slaughter + infected
      data$noninfected_slaughter <- data$noninfected_slaughter + noninfected
      data$slaughter_TP_anim <- data$slaughter_TP_anim + tp
      data$slaughter_FN_anim <- data$slaughter_FN_anim + fn
      data$slaughter_FP_anim <- data$slaughter_FP_anim + fp
      data$slaughter_TN_anim <- data$slaughter_TN_anim + tn
    }
    data$expected_hse_slaughter <- ifelse(
      data$herd_positive == 1L & data$slaughter_total_used > 0L,
      clip01(1 - p_no_slaughter_detection),
      NA_real_
    )
  }

  data$slaughter_pos_anim <- data$slaughter_TP_anim + data$slaughter_FP_anim
  data$slaughter_pos_herd <- as.integer(data$slaughter_pos_anim > 0L)
  data$detected_slaughter_anim <- data$slaughter_TP_anim
  data$detected_slaughter_herd <- as.integer(data$slaughter_TP_anim > 0L)

  data$slaughter_TP_herd <- as.integer(data$herd_positive == 1L & data$slaughter_pos_herd == 1L)
  data$slaughter_FP_herd <- as.integer(data$herd_positive == 0L & data$slaughter_pos_herd == 1L)

  data$total_kill_for_new_monitoring <- ifelse(
    data$detected_slaughter_herd == 1L | data$retest_trp_TP_TP == 1L,
    as.integer(data$herdsize),
    as.integer(data$total_kill_for_new_monitoring)
  )

  data$doublepos <- as.integer(data$retest_trp_TP_TP == 1L & data$detected_slaughter_herd == 1L)

  diag_hse <- ifelse(data$herd_positive == 1L, dplyr::coalesce(data$expected_hse_scenario_program, 0), 0)
  slaughter_hse <- ifelse(data$herd_positive == 1L & data$slaughter_total_used > 0L,
                          dplyr::coalesce(data$expected_hse_slaughter, 0), 0)
  data$expected_hse_whole_program <- ifelse(
    data$herd_positive == 1L,
    clip01(1 - (1 - diag_hse) * (1 - slaughter_hse)),
    NA_real_
  )
  data$program_true_detection_herd <- as.integer(
    data$final_diag_true_detection_herd == 1L | data$detected_slaughter_herd == 1L
  )

  validated <- validate_detection_state(data, period, params)
  attr(validated, "slaughter_performance_log") <- slaughter_performance_log
  validated
}

# Integrated verified dispatcher for v31.12.3.
# The original apply_slaughter_surveillance() above remains untouched and is the
# scientific reference. Candidate A is used only for a single active repetition.
# On the first real period of the first repetition of every simulation, both
# implementations are executed from the same RNG state and must return an
# identical object AND an identical final .Random.seed. The reference RNG state
# is restored before continuing, so this safety check cannot alter the simulation.
.slaughter_rng_snapshot <- function() {
  if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
    list(exists = TRUE, value = get(".Random.seed", envir = .GlobalEnv, inherits = FALSE))
  } else {
    list(exists = FALSE, value = NULL)
  }
}

.slaughter_rng_restore <- function(snapshot) {
  if (isTRUE(snapshot$exists)) {
    assign(".Random.seed", snapshot$value, envir = .GlobalEnv)
  } else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
    rm(".Random.seed", envir = .GlobalEnv)
  }
  invisible(NULL)
}

.slaughter_rng_identical <- function(a, b) {
  identical(isTRUE(a$exists), isTRUE(b$exists)) &&
    (!isTRUE(a$exists) || identical(a$value, b$value))
}

apply_slaughter_surveillance_verified <- function(data, period, params, verify_reference = FALSE) {
  if (!isTRUE(verify_reference)) {
    return(apply_slaughter_surveillance_one_rep_candidate(data, period, params))
  }

  rng_before <- .slaughter_rng_snapshot()
  ref <- apply_slaughter_surveillance(data, period, params)
  rng_after_ref <- .slaughter_rng_snapshot()

  .slaughter_rng_restore(rng_before)
  fast <- tryCatch(
    apply_slaughter_surveillance_one_rep_candidate(data, period, params),
    error = function(e) {
      .slaughter_rng_restore(rng_after_ref)
      stop(
        paste0(
          "Internal safety error: slaughterhouse fast path failed on the first real dataset: ",
          conditionMessage(e)
        ),
        call. = FALSE
      )
    }
  )
  rng_after_fast <- .slaughter_rng_snapshot()

  # Continue from the exact RNG state produced by the scientific reference,
  # regardless of the verification result.
  .slaughter_rng_restore(rng_after_ref)

  if (!identical(ref, fast)) {
    cmp <- all.equal(ref, fast, tolerance = 0, check.attributes = TRUE)
    detail <- if (isTRUE(cmp)) "objects are not byte-identical" else paste(as.character(cmp), collapse = "; ")
    stop(
      paste0(
        "Internal safety error: optimized slaughterhouse surveillance differs from the 31.12.2 reference on the first real dataset. ",
        detail
      ),
      call. = FALSE
    )
  }

  if (!.slaughter_rng_identical(rng_after_ref, rng_after_fast)) {
    stop(
      "Internal safety error: optimized slaughterhouse surveillance changed the RNG state relative to the 31.12.2 reference.",
      call. = FALSE
    )
  }

  fast
}








reset_period_outputs <- function(data) {
  n <- nrow(data)

  # renewed_young_anim n'est volontairement PAS remis à zéro ici : il décrit
  # les renouvellements survenus depuis la surveillance précédente et doit être
  # porté jusqu'au résumé de la surveillance suivante. Il est remis à zéro
  # explicitement après consommation ou lors d'un repeuplement.
  int0 <- c(
    "transported_infected_anim","new_positive_herd_import",
    "risk_criteria_met_n","risk_animals_received_prev","risk_inbound_movements_prev",
    "risk_supplier_herds_prev","planned_followup_sample_size","primary_sampled_animals",
    "primary_test_units","primary_positive_units","primary_TP_units","primary_FP_units",
    "serology_primary_test_units","serology_primary_positive_units","serology_primary_TP_units",
    "serology_primary_FP_units","pool_n","pool_infected_n","pool_positive_n",
    "pool_true_positive_n","pool_false_positive_n","animals_in_positive_pools",
    "infected_in_positive_pools","noninfected_in_positive_pools","bulk_milk_tested",
    "bulk_milk_positive","bulk_milk_TP_herd","bulk_milk_FP_herd","sample_size",
    "positive_anim_eligible","positive_anim","negative_anim","test_TP_anim","test_FN_anim",
    "test_TN_anim","test_FP_anim","test_pos_herd","test_neg_herd","test_TP_herd",
    "test_FP_herd","total_test_pos_anim","program_true_detection_herd","retest_sample_size",
    "retest_true_positive_pool","retest_false_positive_pool","retest_TP_TP_anim",
    "retest_TP_FN_anim","retest_FP_FP_anim","retest_FP_TN_anim","total_retest_pos_anim",
    "retest_trp_pos","test2_TP_herd","test2_FP_herd","final_diag_TP_anim",
    "final_diag_FP_anim","final_diag_pos_anim","final_diag_pos_herd","final_diag_TP_herd",
    "final_diag_FP_herd","final_diag_true_detection_herd","retest_trp_TP_TP",
    "total_kill_for_new_monitoring","slaughter_total_used","infected_slaughter",
    "noninfected_slaughter","slaughter_TP_anim","slaughter_FN_anim","slaughter_FP_anim",
    "slaughter_TN_anim","slaughter_pos_anim","slaughter_pos_herd","detected_slaughter_anim",
    "detected_slaughter_herd","slaughter_TP_herd","slaughter_FP_herd","doublepos"
  )
  for (nm in int0) data[[nm]] <- rep.int(0L, n)
  if (!("renewed_young_anim" %in% names(data))) data$renewed_young_anim <- rep.int(0L, n)
  if (!("movement_source_refill_anim" %in% names(data))) data$movement_source_refill_anim <- rep.int(0L, n)
  if (!("infected_destination_swap_anim" %in% names(data))) data$infected_destination_swap_anim <- rep.int(0L, n)

  data$selected_group <- rep.int(NA_integer_, n)
  data$n_kill_anim_herd <- rep.int(NA_integer_, n)
  data$n_kill_reactors_unconfirmed <- rep.int(NA_integer_, n)

  for (nm in c("selected_for_test","selected_by_rotation","selected_for_serology",
               "bulk_milk_selected","diagnostic_tested_herd")) data[[nm]] <- rep.int(FALSE, n)
  data$risk_eligible_herd <- rep.int(TRUE, n)

  for (nm in c("risk_size_met","risk_animals_received_met",
               "risk_inbound_movements_met","risk_supplier_herds_met")) data[[nm]] <- rep.int(NA, n)

  data$diagnostic_channel <- rep.int("none", n)

  for (nm in c("sensitivityTEST1","specificityTEST1","sensitivityTEST2","specificityTEST2",
               "sensitivity_RETEST","specificity_RETEST","individual_strategy_sensitivity",
               "expected_hse_herd","expected_hse_slaughter","expected_hse_scenario_program",
               "expected_hse_whole_program")) data[[nm]] <- rep.int(NA_real_, n)

  for (key in SLAUGHTER_AGE_KEYS) {
    data[[paste0("slaughter_used_", key)]] <- rep.int(0L, n)
    data[[paste0("infected_slaughter_", key)]] <- rep.int(0L, n)
    data[[paste0("slaughter_TP_", key)]] <- rep.int(0L, n)
    data[[paste0("slaughter_FN_", key)]] <- rep.int(0L, n)
    data[[paste0("slaughter_FP_", key)]] <- rep.int(0L, n)
    data[[paste0("slaughter_TN_", key)]] <- rep.int(0L, n)
    data[[paste0("infected_age_", key)]] <- rep.int(0L, n)
  }
  data
}

























prepare_movements <- function(mouvements_raw) {
  if (is.null(mouvements_raw)) {
    stop("The movement file is unavailable.", call. = FALSE)
  }

  # Le lecteur de l'interface ne charge déjà que quatre colonnes. On construit
  # directement la table technique finale sans copier une deuxième fois tout le
  # fichier, ce qui réduit fortement le pic mémoire sur les gros historiques.
  src <- data.table::as.data.table(mouvements_raw)
  src_names <- names(src)

  if (all(c("source_herd_id", "destination_herd_id", "year", "n_animals") %in% src_names)) {
    provenance_raw <- src[["source_herd_id"]]
    farmid_raw <- src[["destination_herd_id"]]
    year_raw <- src[["year"]]
    n_raw <- src[["n_animals"]]
  } else {
    cleaned_names <- tolower(trimws(src_names))
    if (anyDuplicated(cleaned_names) > 0L) {
      stop("The movement file contains duplicate column names after lower-case normalization.", call. = FALSE)
    }
    farm_name <- if ("farmid" %in% cleaned_names) {
      src_names[match("farmid", cleaned_names)]
    } else if ("herd" %in% cleaned_names) {
      src_names[match("herd", cleaned_names)]
    } else ""
    prov_name <- if ("provenance" %in% cleaned_names) src_names[match("provenance", cleaned_names)] else ""
    year_name <- if ("year" %in% cleaned_names) src_names[match("year", cleaned_names)] else ""
    n_name <- if ("n" %in% cleaned_names) src_names[match("n", cleaned_names)] else ""
    if (!all(nzchar(c(farm_name, prov_name, year_name, n_name)))) {
      stop("The movement file must contain farmid, provenance, year and n (or the four normalized interface names).", call. = FALSE)
    }
    provenance_raw <- src[[prov_name]]
    farmid_raw <- src[[farm_name]]
    year_raw <- src[[year_name]]
    n_raw <- src[[n_name]]
  }

  n_clean <- strict_nonnegative_count(
    n_raw,
    "The n_animals variable in the movement file"
  )
  year_num <- suppressWarnings(as.numeric(year_raw))
  bad_year <- !is.finite(year_num) | year_num <= 0 | abs(year_num - round(year_num)) > 1e-9
  if (any(bad_year)) {
    stop(
      paste0(
        "The year variable in the movement file contains ", sum(bad_year),
        " invalid value(s). Year must be a positive integer."
      ),
      call. = FALSE
    )
  }

  mouv <- data.table::data.table(
    provenance = trimws(as.character(provenance_raw)),
    farmid = trimws(as.character(farmid_raw)),
    year = as.character(as.integer(year_num)),
    n = n_clean
  )

  invalid_id <- is.na(mouv$farmid) | is.na(mouv$provenance) |
    mouv$farmid == "" | mouv$provenance == "" |
    tolower(mouv$farmid) == "null" | tolower(mouv$provenance) == "null" |
    mouv$farmid == mouv$provenance

  mouv <- mouv[!invalid_id & !is.na(n) & n > 0L]
  if (nrow(mouv) == 0L) {
    stop(
      "No valid movement remains after cleaning the movement file. Check source/destination herd_id, year and n_animals.",
      call. = FALSE
    )
  }

  mouv[]
}


# Pré-indexe une seule fois les mouvements par année.
# Les routes sont des volumes annuels sans chronologie. Les exports infectés sont
# ensuite alloués probabilistiquement entre routes selon leurs volumes; aucun ordre
# chronologique artificiel des routes n'est utilisé.
split_movements_by_year <- function(mouvements) {
  if (is.null(mouvements) || nrow(mouvements) == 0L) return(list())
  mouv_dt <- data.table::as.data.table(mouvements)
  years <- unique(as.character(mouv_dt$year))
  out <- lapply(years, function(y) {
    z <- mouv_dt[year == y]
    if ("source_idx" %in% names(z)) {
      data.table::setindexv(z, "source_idx")
      attr(z, "source_rows") <- split(seq_len(nrow(z)), as.character(z$source_idx))
    } else if ("provenance" %in% names(z)) {
      data.table::setindexv(z, "provenance")
    }
    z
  })
  names(out) <- years
  out
}


# Preparation des mouvements pour le moteur. Cette fonction fait en un seul
# passage les appariements aux troupeaux du modèle, conserve les diagnostics
# d'entrée utiles et écarte immédiatement les routes hors population. Les
# doublons source-destination-year sont consolidés en un volume annuel unique;
# le nombre de lignes originales reste toutefois conservé dans movement_records
# pour le critère de risque « nombre de mouvements entrants ».
# Aucun produit cartésien mouvements x répétitions n'est créé.


# ============================================================================
# MOTEUR v30 — CORE CLEAN
# ============================================================================
# Principe:
#   état réel = référence saine exacte de l'year + overrides dynamiques.
#
# La référence saine contient l'âge exact de CHAQUE slot bovin pour chaque year
# simulatede. Elle est calculée une seule fois et partagée par toutes les répétitions.
#
# L'état dynamique contient seulement:
#   - tous les bovins infectés;
#   - les slots susceptibles dont l'âge diffère de la référence saine.
#
# Un slot garde toujours son troupeau d'appartenance. Lors d'un mouvement
# infecté, l'âge de l'infecté est copié dans un slot susceptible de destination;
# le slot source devient le remplacement susceptible correspondant.
# ============================================================================

core_seed <- function(master_seed, rep_id, period = 0L, component = 0L) {
  x <- as.numeric(master_seed) +
    as.numeric(rep_id) * 1000003 +
    as.numeric(period) * 10007 +
    as.numeric(component) * 10000019
  as.integer((x %% 1999999973) + 1)
}

core_empty_events <- function(H) {
  list(
    risk_animals = integer(H),
    risk_moves = integer(H),
    risk_suppliers = integer(H),
    transported = integer(H),
    new_positive_import = integer(H),
    renewed = integer(H),       # routine infection-neutral demographic replacement
    movement_source_refill = integer(H), # source slots vacated by infected movements
    infected_destination_swap = integer(H) # infected-infected replacement at destination
  )
}

core_risk_events_from_movements <- function(state, template, mouvements_by_year,
                                            selected_year, enabled = TRUE) {
  H <- nrow(template)
  events <- core_empty_events(H)

  if (!isTRUE(enabled) ||
      is.null(selected_year) || length(selected_year) == 0L ||
      is.na(selected_year) || !nzchar(as.character(selected_year))) {
    return(events)
  }

  tab <- mouvements_by_year[[as.character(selected_year)]]
  if (is.null(tab) || nrow(tab) == 0L) return(events)

  dt <- data.table::as.data.table(tab)

  # Risk classification uses only routes linking herds present in the current
  # simulated population. At baseline all herd sizes come directly from the
  # uploaded population file. No infection state is moved or modified here.
  valid <- state$active[dt$source_idx] & state$active[dt$destination_idx]
  risk_dt <- dt[valid]

  if (nrow(risk_dt) == 0L) return(events)

  risk <- risk_dt[, .(
    risk_animals = sum(as.numeric(n), na.rm = TRUE),
    risk_moves = sum(as.integer(movement_records), na.rm = TRUE),
    risk_suppliers = data.table::uniqueN(source_idx)
  ), by = destination_idx]

  events$risk_animals[risk$destination_idx] <- as.integer(
    pmin(.Machine$integer.max, risk$risk_animals)
  )
  events$risk_moves[risk$destination_idx] <- as.integer(
    pmin(.Machine$integer.max, risk$risk_moves)
  )
  events$risk_suppliers[risk$destination_idx] <- as.integer(risk$risk_suppliers)
  events
}

validate_baseline_risk_reference_cases <- function() {
  template <- data.frame(
    herd_idx = 1:3,
    farmid = c("H1", "H2", "H3"),
    herdsize = c(20L, 30L, 40L),
    stringsAsFactors = FALSE
  )
  state <- list(active = c(TRUE, TRUE, TRUE))
  mouvements_by_year <- list(
    "2020" = data.table::data.table(
      source_idx = c(1L, 3L, 1L),
      destination_idx = c(2L, 2L, 3L),
      n = c(4L, 6L, 2L),
      movement_records = c(1L, 2L, 1L)
    )
  )

  got <- core_risk_events_from_movements(
    state, template, mouvements_by_year, "2020", enabled = TRUE
  )
  if (!identical(as.integer(got$risk_animals), c(0L, 10L, 2L)) ||
      !identical(as.integer(got$risk_moves), c(0L, 3L, 1L)) ||
      !identical(as.integer(got$risk_suppliers), c(0L, 2L, 1L)) ||
      any(got$transported != 0L) ||
      any(got$new_positive_import != 0L)) {
    stop(
      "Internal error: baseline historical-movement risk classification failed.",
      call. = FALSE
    )
  }

  disabled <- core_risk_events_from_movements(
    state, template, mouvements_by_year, "2020", enabled = FALSE
  )
  if (any(disabled$risk_animals != 0L) ||
      any(disabled$risk_moves != 0L) ||
      any(disabled$risk_suppliers != 0L)) {
    stop(
      "Internal error: baseline risk indicators were created while the risk filter was disabled.",
      call. = FALSE
    )
  }

  invisible(TRUE)
}

# ============================================================================
# DEMOGRAPHIC REVISION B (2026-11-08; experimental, subject to R validation)
# ============================================================================
# The baseline census is a cross-sectional age distribution, NOT longitudinal
# observations of exits. Under the explicit modelling assumption of a stationary
# population receiving replacements in the youngest age class, the probability of exit during
# a transition from completed age a to a+1 is estimated as 1 - C[a+1]/C[a].
# Because a single snapshot can violate the required non-increasing cohort
# profile, counts are fitted with non-increasing isotonic regression first.
# This yields illustrative pseudo-exit probabilities, not estimated mortality.
# Healthy-reference departures are drawn once per run and shared by repetitions.
# A sparse state uses independent draws at its actual age. Demographic renewal
# preserves the replaced animal's infection flag: it is a substitution of age
# and individual identity, not a disease recovery or a new transmission event.
# This modelling convention preserves within-herd infection counts during
# demographic turnover; movements, culling, detection and growth remain able
# to change within-herd prevalence. The healthy reference is only the baseline
# age trajectory for susceptible slots.
# The replacement age in days/months is resampled from the *observed under-one-year*
# age distribution at baseline, rather than being synchronised at day zero.
# This is a within-year age offset only: replacement belongs to age class 0.
# No explicit animal birth, death, sale or historical full-population flow is inferred.

bovine_calibrate_demographic_hazards <- function(age_months) {
  x <- as.integer(age_months)
  if (length(x) == 0L || anyNA(x) || any(x < 0L)) {
    stop("Demography B: initial ages must be non-empty, finite and non-negative.", call. = FALSE)
  }
  # Keep observed ages, including cattle above 180 months at baseline.
  # The last calibration bin includes animals aged 15 years or more.
  # The 180-month ceiling applies to all demographic transitions, with infection status retained.
  bin <- pmin(15L, x %/% 12L) + 1L
  observed <- as.numeric(tabulate(bin, nbins = 16L))
  fit <- pmax(0, -as.numeric(stats::isoreg(seq_len(16L), -observed)$yf))
  if (any(!is.finite(fit))) {
    stop("Demography B: invalid isotonic age calibration.", call. = FALSE)
  }
  exit_prob <- c(
    pmin(1, pmax(0, 1 - fit[2:16] / pmax(fit[1:15], 1e-12))),
    1
  )
  if (anyNA(exit_prob) || any(exit_prob < 0 | exit_prob > 1)) {
    stop("Demography B: renewal probabilities outside [0,1].", call. = FALSE)
  }
  list(
    observed_by_age_year = observed,
    fitted_by_age_year = fit,
    annual_exit_probability = as.numeric(exit_prob),
    method = "stationary_age_profile_isotonic_annual_v1"
  )
}

bovine_draw_demographic_renewal <- function(age_months, exit_prob, seed) {
  ages <- as.integer(age_months)
  n <- length(ages)
  if (n == 0L) return(logical(0))
  if (length(exit_prob) != 16L || anyNA(exit_prob) ||
      any(exit_prob < 0 | exit_prob > 1) || anyNA(ages) || any(ages < 0L)) {
    stop("Demography B: invalid ages or age-specific exit probabilities.", call. = FALSE)
  }
  # Save and restore the caller's global random state: preparation of the
  # reference must not alter unrelated Monte Carlo stochastic components.
  had_rng <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  if (had_rng) old_rng <- get(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  on.exit({
    if (had_rng) {
      assign(".Random.seed", old_rng, envir = .GlobalEnv)
    } else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
      rm(".Random.seed", envir = .GlobalEnv)
    }
  }, add = TRUE)
  set.seed(as.integer(seed))
  age_class <- pmin(16L, ages %/% 12L + 1L)
  stats::runif(n) < exit_prob[age_class]
}

# Draw ages at the annual observation date for newly entering susceptible
# animals. Under-one-year ages are sampled *jointly* in days and completed
# months so their internal consistency is preserved. This is a snapshot-based
# empirical age-offset assumption, not an inferred calving or purchasing model.
# Keep the caller's RNG stream untouched, as for the renewal Bernoulli draws.
bovine_draw_demographic_entry_ages <- function(n, pool_months, pool_days, seed) {
  n <- as.integer(n)
  if (length(n) != 1L || is.na(n) || n < 0L) {
    stop("Demography B: invalid entry count.", call. = FALSE)
  }
  if (n == 0L) return(list(age_months = integer(0), age_days = integer(0)))
  pool_months <- as.integer(pool_months)
  pool_days <- as.integer(pool_days)
  if (length(pool_months) != length(pool_days) ||
      anyNA(pool_months) || anyNA(pool_days)) {
    stop("Demography B: invalid entry-age reference sample.", call. = FALSE)
  }
  valid <- which(pool_months >= 0L & pool_months < 12L &
                   pool_days >= 0L & pool_days < 366L)
  # If no under-one records are present, the warning is emitted during
  # core_build_reference; this zero-day fallback is unvalidated, not a
  # biological estimate of entrants for the importing country.
  if (length(valid) == 0L) {
    return(list(age_months = integer(n), age_days = integer(n)))
  }
  had_rng <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  if (had_rng) old_rng <- get(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  on.exit({
    if (had_rng) {
      assign(".Random.seed", old_rng, envir = .GlobalEnv)
    } else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
      rm(".Random.seed", envir = .GlobalEnv)
    }
  }, add = TRUE)
  set.seed(as.integer(seed))
  ids <- valid[sample.int(length(valid), n, replace = TRUE)]
  list(age_months = pool_months[ids], age_days = pool_days[ids])
}

core_build_reference <- function(slot_template, age_demography, demographic_seed = 1L) {
  N <- as.integer(slot_template$n_slots)
  H <- length(slot_template$herdsize)
  Y <- nrow(age_demography)
  if (N < 1L || H < 1L || Y < 1L) {
    stop("Internal core error: invalid reference dimensions.", call. = FALSE)
  }

  herd_idx <- as.integer(slot_template$herd_idx)
  if (length(herd_idx) != N || anyNA(herd_idx) ||
      any(herd_idx < 1L | herd_idx > H)) {
    stop("Internal core error: invalid herd index in slots.", call. = FALSE)
  }

  age_months_ref <- matrix(0L, nrow = N, ncol = Y)
  age_days_ref <- matrix(0L, nrow = N, ncol = Y)

  names_agg <- c(
    "population_lt1", "population_age1_2", "population_age2_5", "population_age5plus",
    "eligible_test_lt1", "eligible_test_age1_2", "eligible_test_age2_5",
    "eligible_test_age5plus", "nb_test_age_eligible", "age_sum_months"
  )
  herd_ref <- setNames(
    lapply(names_agg, function(z) matrix(0, nrow = H, ncol = Y)),
    names_agg
  )
  renewed_reference <- matrix(0L, nrow = H, ncol = Y)

  test_min <- as.integer(attr(age_demography, "test_age_min_days"))
  test_max <- as.integer(attr(age_demography, "test_age_max_days"))
  step_days <- attr(age_demography, "year_step_days")

  am <- as.integer(slot_template$age_months)
  ad <- as.integer(slot_template$age_days)

  # Preserve every imported age at period 1, regardless of infection status.
  # A susceptible older than 180 months exits only at the next transition.
  demographic_calibration <- bovine_calibrate_demographic_hazards(am)
  exit_prob <- demographic_calibration$annual_exit_probability
  # Use the imported inventory (which is unchanged at period 1) for
  # the empirical under-one-year age distribution of future entrants.
  entry_ref_am <- as.integer(slot_template$age_months)
  entry_ref_ad <- as.integer(slot_template$age_days)
  calf_ref <- which(entry_ref_am >= 0L & entry_ref_am < 12L &
                      entry_ref_ad >= 0L & entry_ref_ad < 366L)
  entry_age_months <- entry_ref_am[calf_ref]
  entry_age_days <- entry_ref_ad[calf_ref]
  if (Y > 1L && length(calf_ref) == 0L) {
    warning("Demography B: no cattle younger than one year in the imported inventory. Adult cattle remain eligible for testing, but automatic entrant ages cannot be calibrated; the existing zero-day entrant fallback will be used. Supply a representative calf-age distribution before interpreting multi-year turnover.", call. = FALSE)
  }

  aggregate_year <- function(y) {
    age_months_ref[, y] <<- am
    age_days_ref[, y] <<- ad
    elig <- ad >= test_min & ad <= test_max

    herd_ref$population_lt1[, y] <<- tabulate(herd_idx[am < 12L], nbins = H)
    herd_ref$population_age1_2[, y] <<- tabulate(
      herd_idx[am >= 12L & am < 24L], nbins = H
    )
    herd_ref$population_age2_5[, y] <<- tabulate(
      herd_idx[am >= 24L & am < 60L], nbins = H
    )
    herd_ref$population_age5plus[, y] <<- tabulate(
      herd_idx[am >= 60L], nbins = H
    )

    herd_ref$eligible_test_lt1[, y] <<- tabulate(
      herd_idx[elig & am < 12L], nbins = H
    )
    herd_ref$eligible_test_age1_2[, y] <<- tabulate(
      herd_idx[elig & am >= 12L & am < 24L], nbins = H
    )
    herd_ref$eligible_test_age2_5[, y] <<- tabulate(
      herd_idx[elig & am >= 24L & am < 60L], nbins = H
    )
    herd_ref$eligible_test_age5plus[, y] <<- tabulate(
      herd_idx[elig & am >= 60L], nbins = H
    )
    herd_ref$nb_test_age_eligible[, y] <<- tabulate(
      herd_idx[elig], nbins = H
    )

    rs <- rowsum(as.numeric(am), herd_idx, reorder = FALSE)
    herd_ref$age_sum_months[, y] <<- as.numeric(rs[, 1L])
    invisible(NULL)
  }

  for (y in seq_len(Y)) {
    aggregate_year(y)
    if (y < Y) {
      d <- if (length(step_days) >= y) as.integer(step_days[y]) else 365L
      am_next <- am + 12L
      ad_next <- ad + d
      # Exogenous yearly renewal, conditional on completed-age category.
      # Each transition uses a separate seed; no additional large NxY array.
      renew <- bovine_draw_demographic_renewal(
        am, exit_prob,
        core_seed(demographic_seed, 0L, y, 8801L)
      ) | (am_next > 180L)
      if (any(renew)) {
        renewed_reference[, y + 1L] <- tabulate(herd_idx[renew], nbins = H)
        entrants <- bovine_draw_demographic_entry_ages(
          sum(renew), entry_age_months, entry_age_days,
          core_seed(demographic_seed, 0L, y, 8803L)
        )
        am_next[renew] <- entrants$age_months
        ad_next[renew] <- entrants$age_days
      }
      am <- as.integer(am_next)
      ad <- as.integer(ad_next)
    }
  }

  list(
    n_slots = N,
    n_herds = H,
    n_years = Y,
    slot_herd = herd_idx,
    herd_start = as.integer(slot_template$herd_start),
    herd_end = as.integer(slot_template$herd_end),
    herdsize = as.integer(slot_template$herdsize),
    initial_age_months = as.integer(slot_template$age_months),
    initial_age_days = as.integer(slot_template$age_days),
    age_months = age_months_ref,
    age_days = age_days_ref,
    herd = herd_ref,
    renewed_reference = renewed_reference,
    entry_age_months = entry_age_months,
    entry_age_days = entry_age_days,
    demographic_calibration = demographic_calibration,
    demographic_seed = as.integer(demographic_seed)
  )
}

core_ref_age_months <- function(reference, slot_id, year) {
  if (length(slot_id) == 0L) return(integer(0))
  reference$age_months[
    as.integer(slot_id) + (as.integer(year) - 1L) * reference$n_slots
  ]
}

core_ref_age_days <- function(reference, slot_id, year) {
  if (length(slot_id) == 0L) return(integer(0))
  reference$age_days[
    as.integer(slot_id) + (as.integer(year) - 1L) * reference$n_slots
  ]
}

core_herd_slots <- function(reference, herd_idx) {
  h <- as.integer(herd_idx)
  if (length(h) != 1L || is.na(h) || h < 1L || h > reference$n_herds) {
    return(integer(0))
  }
  seq.int(reference$herd_start[h], reference$herd_end[h])
}

core_new_state <- function(H) {
  list(
    active = rep.int(TRUE, H),
    dyn = data.table::data.table(
      slot_id = integer(0),
      herd_idx = integer(0),
      age_months = integer(0),
      age_days = integer(0),
      infected = logical(0)
    )
  )
}

core_upsert <- function(state, reference, slot_id, age_months, age_days, infected) {
  slot_id <- as.integer(slot_id)
  if (length(slot_id) == 0L) return(state)
  if (anyNA(slot_id) || any(slot_id < 1L | slot_id > reference$n_slots) ||
      anyDuplicated(slot_id) > 0L) {
    stop("Internal core error: invalid slot_id during update.", call. = FALSE)
  }

  age_months <- rep(as.integer(age_months), length.out = length(slot_id))
  age_days <- rep(as.integer(age_days), length.out = length(slot_id))
  infected <- rep(as.logical(infected), length.out = length(slot_id))
  herd_idx <- reference$slot_herd[slot_id]

  dyn <- state$dyn
  pos <- match(slot_id, dyn$slot_id)
  existing <- !is.na(pos)
  if (any(existing)) {
    p <- pos[existing]
    dyn$age_months[p] <- age_months[existing]
    dyn$age_days[p] <- age_days[existing]
    dyn$infected[p] <- infected[existing]
  }
  if (any(!existing)) {
    add <- data.table::data.table(
      slot_id = slot_id[!existing],
      herd_idx = as.integer(herd_idx[!existing]),
      age_months = age_months[!existing],
      age_days = age_days[!existing],
      infected = infected[!existing]
    )
    dyn <- data.table::rbindlist(list(dyn, add), use.names = TRUE)
  }
  data.table::setorder(dyn, slot_id)
  state$dyn <- dyn
  state
}

core_prune_susceptible_reference_matches <- function(state, reference, year) {
  if (nrow(state$dyn) == 0L) return(state)
  sus <- which(!state$dyn$infected)
  if (length(sus) == 0L) return(state)

  slots <- state$dyn$slot_id[sus]
  ref_am <- core_ref_age_months(reference, slots, year)
  ref_ad <- core_ref_age_days(reference, slots, year)
  drop_local <- state$dyn$age_months[sus] == ref_am &
    state$dyn$age_days[sus] == ref_ad

  if (any(drop_local)) {
    drop_rows <- sus[drop_local]
    state$dyn <- state$dyn[-drop_rows]
  }
  state
}

core_assign_groups <- function(template, params_rep) {
  out <- as.data.frame(template, stringsAsFactors = FALSE)
  H <- nrow(out)
  out$rep_id <- rep.int(1L, H)

  dairy <- if ("is_dairy_herd" %in% names(out)) {
    !is.na(out$is_dairy_herd) & as.logical(out$is_dairy_herd)
  } else rep.int(FALSE, H)

  classic_non_dairy_only <- isTRUE(params_rep$enable_bulk_milk) &&
    identical(resolve_bulk_milk_program_mode(params_rep), "combined")
  classic_ok <- if (classic_non_dairy_only) !dairy else rep.int(TRUE, H)

  G <- as.integer(params_rep$group_divisor)
  n_classic <- sum(classic_ok)
  if (n_classic > 0L && G > n_classic) {
    stop("The number of groups exceeds the number of herds eligible for conventional testing.", call. = FALSE)
  }

  out$group_num <- rep.int(1L, H)
  if (n_classic > 0L) {
    set.seed(as.integer(params_rep$master_seed) + 1L)
    ids <- which(classic_ok)
    ids <- ids[order(stats::runif(length(ids)))]
    out$group_num[ids] <- as.integer(((seq_along(ids) - 1L) %% G) + 1L)
  }

  out$dairy_rotation_rank <- rep.int(0L, H)
  out$dairy_rotation_total <- rep.int(0L, H)
  dairy_ids <- which(dairy)
  if (length(dairy_ids) > 0L) {
    set.seed(as.integer(params_rep$master_seed) + 11L)
    rnd <- stats::runif(length(dairy_ids))
    ord <- order(rnd)
    rank <- integer(length(dairy_ids))
    rank[ord] <- seq_along(dairy_ids)
    out$dairy_rotation_rank[dairy_ids] <- rank
    out$dairy_rotation_total[dairy_ids] <- length(dairy_ids)
  }
  out
}

validate_within_herd_prevalence_params <- function(params) {
  vals <- c(
    as.numeric(params$min_within),
    as.numeric(params$max_within),
    if (as.character(params$within_prev_dist %||% "") %in% c("fixe", "triangulaire", "betapert", "beta"))
      as.numeric(params$within_prev_central) else numeric(0)
  )
  if (length(vals) == 0L || any(!is.finite(vals)) || any(vals <= 0) || any(vals > 1)) {
    stop(
      "Within-herd prevalence parameters must be strictly greater than 0 and no greater than 1 for infected herds.",
      call. = FALSE
    )
  }
  invisible(TRUE)
}

core_initialize_rep <- function(template, reference, params_rep) {
  validate_within_herd_prevalence_params(params_rep)
  H <- nrow(template)
  rep_template <- core_assign_groups(template, params_rep)
  state <- core_new_state(H)

  set.seed(as.integer(params_rep$master_seed) + 2L)
  herd_prev <- as.numeric(draw_distribution(
    1L, params_rep$herd_prev_dist, params_rep$herd_prev_min,
    params_rep$herd_prev_max, params_rep$herd_prev_central,
    params_rep$herd_prev_kappa
  ))[[1L]]

  set.seed(as.integer(params_rep$master_seed) + 3L)
  herd_positive <- as.integer(stats::rbinom(H, 1L, herd_prev))
  target <- integer(H)
  within_draw <- numeric(H)
  pos <- which(herd_positive == 1L)

  if (length(pos) > 0L) {
    within_draw[pos] <- draw_distribution(
      length(pos), params_rep$within_prev_dist, params_rep$min_within,
      params_rep$max_within, params_rep$within_prev_central,
      params_rep$within_prev_kappa
    )
    target[pos] <- rbinom_zero_truncated(
      size = pmax(1L, as.integer(rep_template$herdsize[pos])),
      prob = within_draw[pos]
    )
  }

  set.seed(as.integer(params_rep$master_seed) + 401L)
  for (h in pos[target[pos] > 0L]) {
    k <- as.integer(target[h])
    ids <- core_herd_slots(reference, h)
    chosen <- if (k == length(ids)) ids else ids[sample.int(length(ids), k)]
    # Infection initiale: l'âge réel provient de l'inventaire, afin qu'un infecté
    # >15 ans ne soit pas renouvelé comme le serait un susceptible sain.
    state <- core_upsert(
      state, reference, chosen,
      reference$initial_age_months[chosen],
      reference$initial_age_days[chosen],
      TRUE
    )
  }

  chk <- tabulate(
    state$dyn$herd_idx[state$dyn$infected],
    nbins = H
  )
  if (!identical(as.integer(chk), as.integer(target))) {
    stop("Internal core error: initial allocation of infected cattle is inconsistent.", call. = FALSE)
  }

  rep_template$herd_prevalence <- rep.int(herd_prev, H)
  rep_template$initial_withinherd_prevalence_draw <- within_draw
  rep_template$total_positive_anim <- rep.int(0L, H)
  rep_template$herd_positive <- rep.int(0L, H)
  rep_template$withinherd_prevalence <- rep.int(0, H)

  # The repetition template is immutable during the annual loop. Initialize all
  # period-output columns once here instead of allocating ~100 zero/NA vectors
  # again for every simulated year. core_make_herd_data() always starts from
  # this clean template, so scientific state and RNG streams are unchanged.
  rep_template <- reset_period_outputs(rep_template)

  list(
    template = rep_template,
    state = state,
    initial_target = target
  )
}

core_aggregate <- function(state, reference, year, test_min_days, test_max_days) {
  H <- reference$n_herds
  y <- as.integer(year)

  out <- lapply(reference$herd, function(m) m[, y])
  out$herdsize <- as.integer(reference$herdsize)

  dyn <- state$dyn
  if (nrow(dyn) > 0L) {
    # L'état dynamique ne doit contenir que des troupeaux actifs.
    if (any(!state$active[dyn$herd_idx])) {
      stop("Internal core error: override attached to an inactive herd.", call. = FALSE)
    }

    h <- as.integer(dyn$herd_idx)
    ref_am <- core_ref_age_months(reference, dyn$slot_id, y)
    ref_ad <- core_ref_age_days(reference, dyn$slot_id, y)
    act_am <- as.integer(dyn$age_months)
    act_ad <- as.integer(dyn$age_days)

    add_delta <- function(base, actual_cond, ref_cond) {
      as.numeric(base) +
        tabulate(h[actual_cond], nbins = H) -
        tabulate(h[ref_cond], nbins = H)
    }

    out$population_lt1 <- add_delta(out$population_lt1, act_am < 12L, ref_am < 12L)
    out$population_age1_2 <- add_delta(
      out$population_age1_2,
      act_am >= 12L & act_am < 24L,
      ref_am >= 12L & ref_am < 24L
    )
    out$population_age2_5 <- add_delta(
      out$population_age2_5,
      act_am >= 24L & act_am < 60L,
      ref_am >= 24L & ref_am < 60L
    )
    out$population_age5plus <- add_delta(
      out$population_age5plus,
      act_am >= 60L,
      ref_am >= 60L
    )

    act_elig <- act_ad >= as.integer(test_min_days) & act_ad <= as.integer(test_max_days)
    ref_elig <- ref_ad >= as.integer(test_min_days) & ref_ad <= as.integer(test_max_days)

    out$eligible_test_lt1 <- add_delta(
      out$eligible_test_lt1,
      act_elig & act_am < 12L,
      ref_elig & ref_am < 12L
    )
    out$eligible_test_age1_2 <- add_delta(
      out$eligible_test_age1_2,
      act_elig & act_am >= 12L & act_am < 24L,
      ref_elig & ref_am >= 12L & ref_am < 24L
    )
    out$eligible_test_age2_5 <- add_delta(
      out$eligible_test_age2_5,
      act_elig & act_am >= 24L & act_am < 60L,
      ref_elig & ref_am >= 24L & ref_am < 60L
    )
    out$eligible_test_age5plus <- add_delta(
      out$eligible_test_age5plus,
      act_elig & act_am >= 60L,
      ref_elig & ref_am >= 60L
    )
    out$nb_test_age_eligible <- add_delta(
      out$nb_test_age_eligible,
      act_elig,
      ref_elig
    )

    delta_age <- as.numeric(act_am) - as.numeric(ref_am)
    if (any(delta_age != 0)) {
      rs <- rowsum(delta_age, h, reorder = FALSE)
      idx <- as.integer(rownames(rs))
      out$age_sum_months[idx] <- out$age_sum_months[idx] + as.numeric(rs[, 1L])
    }
  }

  infected_dyn <- if (nrow(dyn) > 0L) dyn[dyn$infected] else dyn
  if (nrow(infected_dyn) > 0L) {
    hi <- as.integer(infected_dyn$herd_idx)
    am <- as.integer(infected_dyn$age_months)
    ad <- as.integer(infected_dyn$age_days)
    elig <- ad >= as.integer(test_min_days) & ad <= as.integer(test_max_days)

    out$total_positive_anim <- tabulate(hi, nbins = H)
    out$infected_age_lt1 <- tabulate(hi[am < 12L], nbins = H)
    out$infected_age_age1_2 <- tabulate(hi[am >= 12L & am < 24L], nbins = H)
    out$infected_age_age2_5 <- tabulate(hi[am >= 24L & am < 60L], nbins = H)
    out$infected_age_age5plus <- tabulate(hi[am >= 60L], nbins = H)
    out$positive_anim_eligible <- tabulate(hi[elig], nbins = H)
  } else {
    out$total_positive_anim <- integer(H)
    out$infected_age_lt1 <- integer(H)
    out$infected_age_age1_2 <- integer(H)
    out$infected_age_age2_5 <- integer(H)
    out$infected_age_age5plus <- integer(H)
    out$positive_anim_eligible <- integer(H)
  }

  # Conversion/validation des agrégats de population.
  int_cols <- c(
    "population_lt1", "population_age1_2", "population_age2_5",
    "population_age5plus", "eligible_test_lt1", "eligible_test_age1_2",
    "eligible_test_age2_5", "eligible_test_age5plus", "nb_test_age_eligible"
  )
  for (nm in int_cols) out[[nm]] <- as.integer(round(out[[nm]]))
  out$mean_age_months <- as.numeric(out$age_sum_months) /
    pmax(1, as.numeric(out$herdsize))

  if (any(
    out$population_lt1 + out$population_age1_2 +
      out$population_age2_5 + out$population_age5plus != out$herdsize
  )) {
    stop("Internal core error: age classes do not preserve herdsize.", call. = FALSE)
  }
  if (any(out$total_positive_anim > out$herdsize)) {
    stop("Internal core error: infected count > herdsize.", call. = FALSE)
  }

  out
}

core_make_herd_data <- function(template, state, reference, year, events,
                                params, use_age_slaughter) {
  idx <- which(state$active)
  # template was reset exactly once in core_initialize_rep() and is never
  # mutated afterwards. Slicing it therefore already yields a clean annual
  # working table; repeating reset_period_outputs() here only reallocates a
  # large number of vectors.
  data <- template[idx, , drop = FALSE]
  if (nrow(data) == 0L) return(data)

  agg <- core_aggregate(
    state, reference, year,
    params$test_age_min_days, params$test_age_max_days
  )
  h <- as.integer(data$herd_idx)

  cols <- c(
    "population_lt1", "population_age1_2", "population_age2_5", "population_age5plus",
    "eligible_test_lt1", "eligible_test_age1_2", "eligible_test_age2_5",
    "eligible_test_age5plus", "nb_test_age_eligible",
    "infected_age_lt1", "infected_age_age1_2", "infected_age_age2_5",
    "infected_age_age5plus", "total_positive_anim", "positive_anim_eligible",
    "mean_age_months"
  )
  for (nm in cols) data[[nm]] <- agg[[nm]][h]

  data$herd_positive <- as.integer(data$total_positive_anim > 0L)
  data$withinherd_prevalence <- ifelse(
    data$herdsize > 0L,
    as.numeric(data$total_positive_anim) / as.numeric(data$herdsize),
    0
  )

  if (isTRUE(use_age_slaughter)) {
    for (key in SLAUGHTER_AGE_KEYS) {
      req <- paste0("slaughter_requested_", key)
      use <- paste0("slaughter_", key)
      pop <- paste0("population_", key)
      if (!(req %in% names(data))) data[[req]] <- 0L
      data[[use]] <- pmin(
        as.integer(data[[pop]]),
        pmax(0L, as.integer(data[[req]]))
      )
    }
    data$slaughter_total_corrected <- as.integer(
      rowSums(data[, SLAUGHTER_COUNT_COLS, drop = FALSE], na.rm = TRUE)
    )
  } else {
    if (!("slaughter_total_input_raw" %in% names(data))) {
      data$slaughter_total_input_raw <- 0L
    }
    data$slaughter_total_corrected <- pmin(
      as.integer(data$herdsize),
      pmax(0L, as.integer(data$slaughter_total_input_raw))
    )
    for (key in SLAUGHTER_AGE_KEYS) data[[paste0("slaughter_", key)]] <- 0L
  }

  data$risk_animals_received_prev <- as.integer(events$risk_animals[h])
  data$risk_inbound_movements_prev <- as.integer(events$risk_moves[h])
  data$risk_supplier_herds_prev <- as.integer(events$risk_suppliers[h])
  data$transported_infected_anim <- as.integer(events$transported[h])
  data$new_positive_herd_import <- as.integer(events$new_positive_import[h])
  data$renewed_young_anim <- as.integer(events$renewed[h])
  data$movement_source_refill_anim <- as.integer(events$movement_source_refill[h])
  data$infected_destination_swap_anim <- as.integer(events$infected_destination_swap[h])
  data
}

core_infected_slots_in_herd <- function(state, herd_idx) {
  if (nrow(state$dyn) == 0L) return(integer(0))
  state$dyn$slot_id[
    state$dyn$herd_idx == as.integer(herd_idx) & state$dyn$infected
  ]
}

core_growth <- function(state, reference, template, params_rep, year) {
  H <- nrow(template)
  infected_count <- if (nrow(state$dyn) > 0L) {
    tabulate(
      state$dyn$herd_idx[state$dyn$infected],
      nbins = H
    )
  } else integer(H)

  pos <- which(state$active & infected_count > 0L)
  if (length(pos) == 0L) return(state)

  # Sparse state: index infected slots by herd once. The previous implementation
  # rescanned state$dyn for every infected herd (O(P * D)). split() preserves
  # the original slot order, hence sampling and RNG results are unchanged.
  infected_dyn <- state$dyn[state$dyn$infected, c("herd_idx", "slot_id"), drop = FALSE]
  infected_slots_by_herd <- split(
    as.integer(infected_dyn$slot_id),
    as.character(infected_dyn$herd_idx)
  )

  set.seed(as.integer(params_rep$master_seed) + 2500L + as.integer(year))
  g <- draw_distribution(
    length(pos), params_rep$wh_growth_dist, params_rep$wh_growth_min,
    params_rep$wh_growth_max, params_rep$wh_growth_central,
    params_rep$wh_growth_kappa
  )
  gs <- draw_withinherd_si_growth(
    infected_count[pos],
    as.integer(template$herdsize[pos]),
    g
  )

  set.seed(as.integer(params_rep$master_seed) + 2550L + as.integer(year))
  for (j in which(gs$new_infections > 0L)) {
    h <- pos[j]
    k <- as.integer(gs$new_infections[j])
    herd_slots <- core_herd_slots(reference, h)
    inf_slots <- infected_slots_by_herd[[as.character(h)]]
    if (is.null(inf_slots)) inf_slots <- integer(0)
    susceptible <- if (length(inf_slots) == 0L) {
      herd_slots
    } else {
      herd_slots[!(herd_slots %in% inf_slots)]
    }
    if (k > length(susceptible)) {
      stop("Internal core error: new infections > susceptible cattle.", call. = FALSE)
    }
    chosen <- if (k == length(susceptible)) {
      susceptible
    } else susceptible[sample.int(length(susceptible), k)]

    pos_dyn <- match(chosen, state$dyn$slot_id)
    has_dyn <- !is.na(pos_dyn)
    am <- core_ref_age_months(reference, chosen, year)
    ad <- core_ref_age_days(reference, chosen, year)
    if (any(has_dyn)) {
      am[has_dyn] <- state$dyn$age_months[pos_dyn[has_dyn]]
      ad[has_dyn] <- state$dyn$age_days[pos_dyn[has_dyn]]
    }
    state <- core_upsert(state, reference, chosen, am, ad, TRUE)
  }

  state
}

core_advance_one_year <- function(state, reference, year, age_demography,
                                  repetition_seed = 1L) {
  y <- as.integer(year)
  next_year <- y + 1L
  H <- reference$n_herds
  if (next_year > reference$n_years) {
    return(list(state = state, renewed = integer(H)))
  }

  renewed <- as.integer(reference$renewed_reference[, next_year])
  dyn <- state$dyn
  if (nrow(dyn) == 0L) {
    return(list(state = state, renewed = renewed))
  }

  step_days <- attr(age_demography, "year_step_days")
  d <- if (length(step_days) >= y) as.integer(step_days[y]) else 365L

  # The reference is only a shared baseline. For a sparse infected/age-shifted
  # animal, exit depends on its ACTUAL age, not on the reference slot's age.
  ref_am_now <- core_ref_age_months(reference, dyn$slot_id, y)
  ref_am_next <- core_ref_age_months(reference, dyn$slot_id, next_year)
  ref_would_renew <- ref_am_next != ref_am_now + 12L

  next_am <- as.integer(dyn$age_months + 12L)
  next_ad <- as.integer(dyn$age_days + d)
  # Demographic substitution is infection-neutral. Every sparse position may
  # be renewed according to its ACTUAL age, including an infected position.
  # Its replacement inherits the same infected flag; only age changes.
  candidate_renew <- bovine_draw_demographic_renewal(
    dyn$age_months,
    reference$demographic_calibration$annual_exit_probability,
    core_seed(repetition_seed, 1L, y, 8802L)
  ) | (next_am > 180L)
  actual_renew <- candidate_renew
  infections_before <- sum(dyn$infected)

  # Reconcile sparse departures against the healthy-reference departures.
  # A sparse infected state is always retained after age substitution, even
  # if the new age equals the healthy reference age in that position.
  correction <- as.integer(actual_renew) - as.integer(ref_would_renew)
  if (any(correction != 0L)) {
    rs <- rowsum(correction, dyn$herd_idx, reorder = FALSE)
    idx <- as.integer(rownames(rs))
    renewed[idx] <- renewed[idx] + as.integer(rs[, 1L])
  }
  if (any(renewed < 0L) || any(renewed > reference$herdsize)) {
    stop("Internal core error: invalid number of demographic renewals.", call. = FALSE)
  }

  if (any(actual_renew)) {
    entrants <- bovine_draw_demographic_entry_ages(
      sum(actual_renew), reference$entry_age_months, reference$entry_age_days,
      core_seed(repetition_seed, 1L, y, 8804L)
    )
    next_am[actual_renew] <- entrants$age_months
    next_ad[actual_renew] <- entrants$age_days
    # Intentionally do not change dyn$infected: demographic substitution is
    # infection-neutral and must not manufacture recovery or transmission.
  }
  if (sum(dyn$infected) != infections_before) {
    stop("Internal core error: infection changed during demographic renewal.", call. = FALSE)
  }
  dyn$age_months <- next_am
  dyn$age_days <- next_ad
  state$dyn <- dyn
  state <- core_prune_susceptible_reference_matches(state, reference, next_year)

  list(state = state, renewed = as.integer(renewed))
}

core_remove_herds <- function(state, herd_ids) {
  herd_ids <- unique(as.integer(herd_ids))
  herd_ids <- herd_ids[!is.na(herd_ids)]
  if (length(herd_ids) == 0L) return(state)
  state$active[herd_ids] <- FALSE
  if (nrow(state$dyn) > 0L) {
    state$dyn <- state$dyn[!(state$dyn$herd_idx %in% herd_ids)]
  }
  state
}

core_repopulate <- function(state, herd_ids) {
  herd_ids <- unique(as.integer(herd_ids))
  herd_ids <- herd_ids[!is.na(herd_ids)]
  if (length(herd_ids) == 0L) return(state)
  if (any(state$active[herd_ids])) {
    stop("Internal core error: attempt to repopulate an already active herd.", call. = FALSE)
  }
  # Les overrides ont été supprimés au dépeuplement. Réactiver le troupeau suffit:
  # il revient exactement sur la référence saine de l'year courante.
  state$active[herd_ids] <- TRUE
  state
}

core_run_movements <- function(state, reference, template, mouvements_by_year,
                               selected_year, year, params_rep) {
  H <- nrow(template)

  # Risk indicators are derived from the same annual movement input used for
  # this transition. This calculation is observational: infection propagation
  # is performed separately below.
  events <- core_risk_events_from_movements(
    state = state,
    template = template,
    mouvements_by_year = mouvements_by_year,
    selected_year = selected_year,
    enabled = isTRUE(params_rep$enable_risk_filter)
  )

  if (is.null(selected_year) || is.na(selected_year) || !nzchar(selected_year)) {
    return(list(state = state, events = events))
  }

  tab <- mouvements_by_year[[as.character(selected_year)]]
  if (is.null(tab) || nrow(tab) == 0L) {
    return(list(state = state, events = events))
  }

  dt <- data.table::as.data.table(tab)
  source_rows <- attr(tab, "source_rows", exact = TRUE)
  if (is.null(source_rows)) {
    # Backward-compatible fallback for prepared_static objects created by an
    # older engine version. New preparations build this index once.
    source_rows <- split(seq_len(nrow(dt)), as.character(dt$source_idx))
  }

  infected_before <- if (nrow(state$dyn) > 0L) {
    tabulate(
      state$dyn$herd_idx[state$dyn$infected],
      nbins = H
    )
  } else integer(H)
  positive_sources <- which(state$active & infected_before > 0L)
  if (length(positive_sources) == 0L) {
    return(list(state = state, events = events))
  }

  # Pre-index infected dynamic rows once. The old code rescanned the complete
  # sparse dynamic state for every positive source herd. Row positions remain
  # stable during the export phase because pruning is deferred until all exports
  # have been applied; imports still occur afterwards exactly as before.
  infected_rows <- which(state$dyn$infected)
  infected_rows_by_source <- split(
    infected_rows,
    as.character(state$dyn$herd_idx[infected_rows])
  )

  # Accumulate incoming cattle in chunks. Repeated c(vector, new_values) inside
  # the route loop repeatedly copied the complete vector and became costly for
  # large movement networks. List accumulation preserves the exact ordering.
  incoming_dest_parts <- list()
  incoming_am_parts <- list()
  incoming_ad_parts <- list()
  incoming_source_parts <- list()
  incoming_part_i <- 0L
  infected_total_before <- sum(state$dyn$infected)
  all_export_source_slots <- integer(0)

  set.seed(core_seed(params_rep$master_seed, 1L, year, 71L))

  for (src in positive_sources) {
    rows <- source_rows[[as.character(src)]]
    if (is.null(rows) || length(rows) == 0L) next
    routes <- dt[rows]
    # Source is active by construction (positive_sources); only active
    # destinations can receive movements. Filtering here avoids scanning and
    # copying every route in the historical year when infection is sparse.
    routes <- routes[state$active[routes$destination_idx]]
    if (nrow(routes) == 0L) next
    I <- as.integer(infected_before[src])
    M <- draw_infected_exports_from_volume(
      herdsize = as.integer(template$herdsize[src]),
      infected = I,
      movement_volume = sum(as.numeric(routes$n), na.rm = TRUE)
    )
    if (M <= 0L) next

    alloc <- allocate_exports_to_routes(as.numeric(routes$n), M)
    inf_rows <- infected_rows_by_source[[as.character(src)]]
    if (is.null(inf_rows)) inf_rows <- integer(0)
    if (length(inf_rows) < M) {
      stop("Internal core movement error: insufficient infected cattle at source.", call. = FALSE)
    }
    mover_rows <- if (M == length(inf_rows)) {
      inf_rows
    } else inf_rows[sample.int(length(inf_rows), M)]
    if (length(mover_rows) > 1L) {
      mover_rows <- mover_rows[sample.int(length(mover_rows))]
    }

    mover_am <- state$dyn$age_months[mover_rows]
    mover_ad <- state$dyn$age_days[mover_rows]

    # Free the source slots without classifying the transfers as routine turnover.
    # The source slot returns to its healthy reference state in the SAME year.
    mover_slots <- as.integer(state$dyn$slot_id[mover_rows])
    state$dyn$infected[mover_rows] <- FALSE
    state$dyn$age_months[mover_rows] <- core_ref_age_months(reference, mover_slots, year)
    state$dyn$age_days[mover_rows] <- core_ref_age_days(reference, mover_slots, year)
    all_export_source_slots <- c(all_export_source_slots, mover_slots)
    events$movement_source_refill[src] <- events$movement_source_refill[src] + M

    cursor <- 1L
    for (j in seq_along(alloc)) {
      m <- as.integer(alloc[j])
      if (m <= 0L) next
      take <- cursor:(cursor + m - 1L)
      dst <- as.integer(routes$destination_idx[j])
      incoming_part_i <- incoming_part_i + 1L
      incoming_dest_parts[[incoming_part_i]] <- rep.int(dst, m)
      incoming_am_parts[[incoming_part_i]] <- mover_am[take]
      incoming_ad_parts[[incoming_part_i]] <- mover_ad[take]
      incoming_source_parts[[incoming_part_i]] <- mover_slots[take]
      events$transported[dst] <- events$transported[dst] + m
      cursor <- cursor + m
    }
    if (cursor - 1L != M) {
      stop("Internal core movement error: incomplete export allocation.", call. = FALSE)
    }
  }

  # All exports precede all imports in the scientific model. Pruning once here
  # is therefore state-equivalent to pruning after each source, while avoiding
  # repeated scans/copies of state$dyn and keeping pre-indexed row positions valid.
  state <- core_prune_susceptible_reference_matches(state, reference, year)

  incoming_dest <- if (incoming_part_i > 0L) {
    as.integer(unlist(incoming_dest_parts, use.names = FALSE))
  } else integer(0)
  incoming_am <- if (incoming_part_i > 0L) {
    as.integer(unlist(incoming_am_parts, use.names = FALSE))
  } else integer(0)
  incoming_ad <- if (incoming_part_i > 0L) {
    as.integer(unlist(incoming_ad_parts, use.names = FALSE))
  } else integer(0)
  incoming_source <- if (incoming_part_i > 0L) {
    as.integer(unlist(incoming_source_parts, use.names = FALSE))
  } else integer(0)

  if (sum(events$transported) != length(incoming_dest) ||
      length(incoming_source) != length(incoming_dest) ||
      anyDuplicated(incoming_source)) {
    stop("Internal core movement error: invalid transport conservation.", call. = FALSE)
  }

  if (length(incoming_dest) > 0L) {
    groups <- split(seq_along(incoming_dest), incoming_dest)

    for (dst_name in names(groups)) {
      dst <- as.integer(dst_name)
      incoming_idx <- groups[[dst_name]]
      herd_slots <- core_herd_slots(reference, dst)
      infected_slots <- core_infected_slots_in_herd(state, dst)
      susceptible <- if (length(infected_slots) == 0L) {
        herd_slots
      } else {
        herd_slots[!(herd_slots %in% infected_slots)]
      }

      n_in <- length(incoming_idx)
      n_eff <- min(length(susceptible), n_in)
      kept <- if (n_eff == 0L) integer(0) else if (n_eff == n_in) {
        incoming_idx
      } else incoming_idx[sample.int(n_in, n_eff)]
      if (n_eff > 0L) {
        resident <- if (n_eff == length(susceptible)) {
          susceptible
        } else susceptible[sample.int(length(susceptible), n_eff)]
        state <- core_upsert(state, reference, resident,
                             incoming_am[kept], incoming_ad[kept], TRUE)
      }

      # No incoming infected animal is silently discarded: once all susceptible
      # residents have been displaced, an infected entrant replaces an infected
      # resident. The displaced infected state backfills a vacated source slot.
      # This is a compensating infected-to-infected exchange (not an observed
      # reverse transport); it conserves infections without exceeding herd size.
      overflow <- incoming_idx[!(incoming_idx %in% kept)]
      for (ix in overflow) {
        infected_residents <- core_infected_slots_in_herd(state, dst)
        if (length(infected_residents) == 0L) {
          stop("Internal movement error: no infected resident for full-herd replacement.", call. = FALSE)
        }
        target <- infected_residents[sample.int(length(infected_residents), 1L)]
        row_target <- match(target, state$dyn$slot_id)
        displaced_am <- as.integer(state$dyn$age_months[row_target])
        displaced_ad <- as.integer(state$dyn$age_days[row_target])
        backfill <- as.integer(incoming_source[ix])
        infected_slots_now <- state$dyn$slot_id[state$dyn$infected]
        if (backfill %in% infected_slots_now) {
          # The original source slot may already have received another import;
          # choose another vacated source slot to retain the displaced infection.
          free_exports <- all_export_source_slots[
            !(all_export_source_slots %in% infected_slots_now)]
          if (length(free_exports) == 0L) {
            stop("Internal movement error: no vacated source slot for infection-conserving swap.", call. = FALSE)
          }
          backfill <- free_exports[1L]
        }
        state <- core_upsert(state, reference, c(backfill, target),
          c(displaced_am, incoming_am[ix]),
          c(displaced_ad, incoming_ad[ix]), c(TRUE, TRUE))
        events$infected_destination_swap[dst] <-
          events$infected_destination_swap[dst] + 1L
      }
    }
  }

  infected_after <- if (nrow(state$dyn) > 0L) {
    tabulate(
      state$dyn$herd_idx[state$dyn$infected],
      nbins = H
    )
  } else integer(H)
  events$new_positive_import <- as.integer(
    infected_before == 0L & infected_after > 0L
  )
  if (sum(infected_after) != infected_total_before) {
    stop("Internal movement error: infected animals not conserved across movement exchange.", call. = FALSE)
  }
  if (sum(events$transported) != sum(events$movement_source_refill)) {
    stop("Internal movement error: transport and source refill counts differ.", call. = FALSE)
  }

  list(state = state, events = events)
}

# Regression checks for method B: full infected destinations and baseline ages.
# This models an incoming infected animal replacing an infected resident using
# a compensating transfer back to a vacated source slot. The latter is a
# computational convention, not a claim that a reverse shipment was observed.
validate_core_movement_saturated_reference_cases <- function() {
  had_rng <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  if (had_rng) saved_rng <- get(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  on.exit({
    if (had_rng) assign(".Random.seed", saved_rng, envir = .GlobalEnv)
    else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE))
      rm(".Random.seed", envir = .GlobalEnv)
  }, add = TRUE)
  ages <- as.integer(c(181L, 24L, 30L, 36L))
  days <- as.integer(round(ages * 365.25 / 12))
  slots <- list(
    herd_idx = c(1L, 1L, 2L, 2L),
    age_months = ages, age_days = days,
    herd_start = c(1L, 3L), herd_end = c(2L, 4L),
    herdsize = c(2L, 2L), n_slots = 4L
  )
  ag <- build_age_demography(ages, 2L,
    test_age_min_days = 1L, test_age_max_days = .Machine$integer.max,
    reference_date = as.Date("2026-11-09"))
  # This all-adult synthetic test intentionally triggers the calf warning.
  ref <- suppressWarnings(core_build_reference(slots, ag, demographic_seed = 911L))
  if (!identical(as.integer(ref$age_months[, 1L]), ages) ||
      !identical(as.integer(ref$age_days[, 1L]), days)) {
    stop("Reference test failed: baseline ages changed on import.", call. = FALSE)
  }
  all_infected <- core_upsert(core_new_state(2L), ref,
    1:4, ages, days, rep.int(TRUE, 4L))
  eligibility <- core_aggregate(all_infected, ref, 1L, 1L, .Machine$integer.max)
  if (sum(eligibility$positive_anim_eligible) != 4L) {
    stop("Reference test failed: no-upper-limit eligibility.", call. = FALSE)
  }
  template <- data.frame(herd_idx = 1:2,
    herdsize = c(2L, 2L), farmid = c("A", "B"))
  move <- data.table::data.table(
    source_idx = 1L, destination_idx = 2L,
    n = 1L, movement_records = 1L)
  move_result <- core_run_movements(all_infected, ref, template,
    list("2024" = move), "2024", 1L,
    list(enable_risk_filter = FALSE, master_seed = 1234L))
  st <- move_result$state
  ev <- move_result$events
  if (sum(st$dyn$infected) != 4L ||
      any(tabulate(st$dyn$herd_idx[st$dyn$infected], nbins = 2L) != c(2L, 2L)) ||
      ev$transported[2L] != 1L ||
      ev$movement_source_refill[1L] != 1L ||
      ev$infected_destination_swap[2L] != 1L ||
      any(ev$renewed != 0L)) {
    stop("Reference test failed: movement into saturated infected herd.", call. = FALSE)
  }
  # A susceptible destination slot must accept an infected migrant without swap.
  partly <- core_upsert(core_new_state(2L), ref, 1L, ages[1L], days[1L], TRUE)
  mov2 <- data.table::data.table(source_idx = 1L,
    destination_idx = 2L, n = 2L, movement_records = 1L)
  res2 <- core_run_movements(partly, ref, template,
    list("2024" = mov2), "2024", 1L,
    list(enable_risk_filter = FALSE, master_seed = 1234L))
  if (sum(res2$state$dyn$infected) != 1L ||
      res2$events$infected_destination_swap[2L] != 0L ||
      res2$events$movement_source_refill[1L] != 1L) {
    stop("Reference test failed: infected import into susceptible destination.", call. = FALSE)
  }
  invisible(TRUE)
}

core_relabel_rep <- function(x, rep_actual) {
  if (!is.null(x) && nrow(x) > 0L && "rep_id" %in% names(x)) {
    x$rep_id <- rep.int(as.integer(rep_actual), nrow(x))
  }
  x
}

validate_core_clean_reference_cases <- function() {
  # Self-tests must not modify the caller's global RNG state.
  had_rng_at_entry <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  if (had_rng_at_entry) rng_at_entry <- get(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  on.exit({
    if (had_rng_at_entry) {
      assign(".Random.seed", rng_at_entry, envir = .GlobalEnv)
    } else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
      rm(".Random.seed", envir = .GlobalEnv)
    }
  }, add = TRUE)
  slot_template <- list(
    herd_idx = as.integer(c(1, 1, 1, 2, 2)),
    age_months = as.integer(c(11, 12, 181, 5, 60)),
    age_days = as.integer(c(330, 365, 5520, 150, 1825)),
    herd_start = c(1L, 4L),
    herd_end = c(3L, 5L),
    herdsize = c(3L, 2L),
    n_slots = 5L
  )
  demo <- build_age_demography(
    slot_template$age_months, n_years = 2L,
    test_age_min_days = 200L, test_age_max_days = 6000L,
    reference_date = as.Date("2024-01-01")
  )
  ref <- core_build_reference(slot_template, demo, demographic_seed = 20261108L)
  st <- core_new_state(2L)

  # At year 1 the pre-existing old infected animal retains its true age.
  st <- core_upsert(st, ref, 3L, 181L, 5520L, TRUE)
  agg <- core_aggregate(st, ref, 1L, 200L, 6000L)
  if (!identical(agg$herdsize, c(3L, 2L)) ||
      !identical(agg$total_positive_anim, c(1L, 0L)) ||
      agg$population_age5plus[1L] != 1L ||
      agg$population_lt1[1L] != 1L ||
      agg$infected_age_age5plus[1L] != 1L) {
    stop("Internal error: demography-B initial aggregation failed.", call. = FALSE)
  }
  if (!isTRUE(all.equal(ref$demographic_calibration$annual_exit_probability[16L], 1))) {
    stop("Internal error: demography-B 15-year maximum failed.", call. = FALSE)
  }
  if (sum(ref$renewed_reference[, 2L]) < 0L) {
    stop("Internal error: invalid reference renewal count.", call. = FALSE)
  }
  adv <- core_advance_one_year(st, ref, 1L, demo, repetition_seed = 20261108L)
  st2 <- adv$state
  row3 <- match(3L, st2$dyn$slot_id)
  # An initially over-age infected animal is replaced at the first annual
  # transition; the replacement remains infected and has an empirical calf age.
  if (is.na(row3) || !isTRUE(st2$dyn$infected[row3]) ||
      st2$dyn$age_months[row3] >= 12L ||
      st2$dyn$age_days[row3] >= 366L ||
      adv$renewed[1L] < 1L) {
    stop("Internal error: infected demographic replacement did not preserve infection.", call. = FALSE)
  }
  # One-slot infected population: the healthy reference also replaces it,
  # so the renewal count is exactly one and infection remains present.
  single <- list(herd_idx = 1L, age_months = 181L,
                 age_days = 5510L, herd_start = 1L,
                 herd_end = 1L, herdsize = 1L, n_slots = 1L)
  single_demo <- build_age_demography(single$age_months, 2L,
      test_age_min_days = 1L, test_age_max_days = 6000L,
      reference_date = as.Date("2024-01-01"))
  single_ref <- suppressWarnings(core_build_reference(single, single_demo,
      demographic_seed = 314159L))
  single_state <- core_upsert(core_new_state(1L), single_ref,
                             1L, 181L, 5510L, TRUE)
  single_adv <- core_advance_one_year(single_state, single_ref, 1L,
                                      single_demo, repetition_seed = 271828L)
  if (single_adv$renewed[1L] != 1L || nrow(single_adv$state$dyn) != 1L ||
      !single_adv$state$dyn$infected[1L] ||
      single_adv$state$dyn$age_months[1L] >= 12L) {
    stop("Internal error: infected replacement must retain infection and count one renewal.", call. = FALSE)
  }
  if (any(adv$renewed < 0L) ||
      any(core_aggregate(st2, ref, 2L, 200L, 6000L)$herdsize != c(3L, 2L))) {
    stop("Internal error: demography-B conserved herd capacity failed.", call. = FALSE)
  }
  # The Gregorian calendar is respected for ages not renewed, and seed draws
  # are independent of the surrounding RNG state.
  set.seed(271828L)
  before <- get(".Random.seed", envir = .GlobalEnv)
  x <- bovine_draw_demographic_renewal(c(0L, 24L, 180L),
       ref$demographic_calibration$annual_exit_probability, 12345L)
  after <- get(".Random.seed", envir = .GlobalEnv)
  if (!identical(before, after) || length(x) != 3L || !x[3L] ||
      !identical(x, bovine_draw_demographic_renewal(c(0L, 24L, 180L),
           ref$demographic_calibration$annual_exit_probability, 12345L))) {
    stop("Internal error: demography-B deterministic RNG protection failed.", call. = FALSE)
  }
  # Non-zero empirical calf offsets must remain reproducible and preserve RNG.
  calf_pool_m <- rep(0:11, each = 10L)
  calf_pool_d <- as.integer(round(calf_pool_m * 365.25 / 12))
  rng_saved <- get(".Random.seed", envir = .GlobalEnv)
  entrants <- bovine_draw_demographic_entry_ages(
    500L, calf_pool_m, calf_pool_d, seed = 13579L
  )
  if (!identical(rng_saved, get(".Random.seed", envir = .GlobalEnv)) ||
      !identical(entrants,
        bovine_draw_demographic_entry_ages(500L, calf_pool_m, calf_pool_d, 13579L)) ||
      mean(entrants$age_days > 0L) < 0.8 ||
      any(entrants$age_months < 0L | entrants$age_months >= 12L) ||
      any(entrants$age_days < 0L | entrants$age_days >= 366L)) {
    stop("Internal error: demography-B empirical entry-age sampling failed.", call. = FALSE)
  }
  invisible(TRUE)
}


core_run_rep <- function(prepared_static, params, rep_actual, movement_seq, slaughter_seq) {
  template <- prepared_static$tub
  reference <- prepared_static$healthy_reference
  age_demography <- prepared_static$age_demography
  mouvements_by_year <- prepared_static$mouvements_by_year
  slaughter_by_year <- prepared_static$slaughter_by_year
  use_age_slaughter <- prepared_static$use_age_slaughter

  Y <- as.integer(params$n_years)
  H <- nrow(template)

  params_rep <- params
  params_rep$n_rep <- 1L
  params_rep$master_seed <- core_seed(params$master_seed, rep_actual, 0L, 3L)

  timing <- list()
  ti <- 0L
  collect_timing <- !isTRUE(params$optimization_fast_mode) && !identical(params$collect_timing_profile, FALSE)
  tic <- function() {
    if (collect_timing) unname(proc.time()[["elapsed"]]) else 0
  }
  add_timing <- function(phase, period, started, timing_level = "detail") {
    if (!collect_timing) return(invisible(NULL))
    ti <<- ti + 1L
    timing[[ti]] <<- tibble::tibble(
      rep_id = as.integer(rep_actual),
      phase = as.character(phase),
      period = as.integer(period),
      timing_level = as.character(timing_level),
      elapsed_seconds = as.numeric(unname(proc.time()[["elapsed"]]) - started)
    )
  }

  # Historical-year lookup is available before the first surveillance round so
  # baseline risk eligibility can use the uploaded historical movement data.
  movement_year_lookup <- historical_year_lookup_for_rep(movement_seq, rep_actual)
  slaughter_year_lookup <- historical_year_lookup_for_rep(slaughter_seq, rep_actual)

  t0 <- tic()
  init <- core_initialize_rep(template, reference, params_rep)
  rep_template <- init$template
  state <- init$state

  # BASELINE / YEAR-1 RISK CLASSIFICATION
  # The population structure comes from the uploaded inventory. If the risk
  # filter is enabled, movement-based risk indicators are calculated from the
  # historical movement year sampled for this repetition and year 1.
  # These historical movements are NOT applied to the infection state before
  # surveillance; they are covariates used only to decide which herds are
  # eligible for active surveillance.
  baseline_movement_year <- unname(movement_year_lookup[as.character(1L)])
  if (length(baseline_movement_year) == 0L ||
      is.na(baseline_movement_year[[1L]])) {
    baseline_movement_year <- NA_character_
  }
  events <- core_risk_events_from_movements(
    state = state,
    template = rep_template,
    mouvements_by_year = mouvements_by_year,
    selected_year = baseline_movement_year[[1L]],
    enabled = isTRUE(params_rep$enable_risk_filter)
  )

  current <- core_make_herd_data(
    rep_template, state, reference, 1L, events,
    params_rep, use_age_slaughter
  )
  add_timing("sparse_initialization_and_baseline_risk", 1L, t0)

  summaries <- list()
  si <- 1L
  t0 <- tic()
  summaries[[si]] <- core_relabel_rep(
    summary_state_table_fast(current, 1L, "begin", params_rep),
    rep_actual
  )
  add_timing("start_of_year_state_summary", 1L, t0)

  performance <- list()
  pi <- 0L
  performance_log_limit <- suppressWarnings(as.integer(params$performance_log_max_reps %||% 1000L))
  if (!is.finite(performance_log_limit) || performance_log_limit < 0L) performance_log_limit <- 0L
  keep_performance_log_this_rep <- rep_actual <= performance_log_limit
  selection <- list()
  sli <- 0L
  # Append-only repopulation log + direct due-year index. Repeated rbind() in
  # the annual loop caused quadratic copying when many herds were detected.
  repop_log_parts <- vector("list", max(1L, Y))
  repop_li <- 0L
  repop_due_by_year <- vector("list", max(1L, Y))

  final_data <- rep_template[0, , drop = FALSE]
  final_check <- tibble::tibble(
    n_total_positive_gt_herdsize = 0L,
    n_herd_negative_with_positive_anim = 0L,
    n_herd_positive_with_zero_positive_anim = 0L,
    n_negative_values = 0L,
    n_invalid_group_numbers = 0L
  )
  final_duplicates <- tibble::tibble(
    rep_id = integer(0), farmid = character(0), n = integer(0)
  )

  for (yr in seq_len(Y)) {
    selected_slaughter_year <- unname(slaughter_year_lookup[as.character(yr)])
    if (length(selected_slaughter_year) == 0L || is.na(selected_slaughter_year[[1L]])) {
      selected_slaughter_year <- NA_character_
    }
    current <- apply_slaughter_year_inputs(
      current, slaughter_by_year, selected_slaughter_year[[1L]], use_age_slaughter
    )

    t0 <- tic()
    if (nrow(current) > 0L) {
      end <- detection_period(
        current, yr, params_rep,
        verify_slaughter_reference = (as.integer(rep_actual) == 1L && as.integer(yr) == 1L)
      )
    } else {
      end <- current
      attr(end, "realized_performance_log") <- empty_realized_performance_log()
    }
    add_timing("diagnostic_and_slaughterhouse_surveillance", yr, t0, timing_level = "total")

    detailed_detection_timing <- attr(end, "detection_timing_profile")
    attr(end, "detection_timing_profile") <- NULL
    if (!is.null(detailed_detection_timing) && nrow(detailed_detection_timing) > 0L) {
      detailed_detection_timing$rep_id <- rep.int(as.integer(rep_actual), nrow(detailed_detection_timing))
      detailed_detection_timing$timing_level <- rep.int("detail", nrow(detailed_detection_timing))
      detailed_detection_timing <- detailed_detection_timing[, c(
        "rep_id", "phase", "period", "timing_level", "elapsed_seconds"
      )]
      ti <- ti + 1L
      timing[[ti]] <- detailed_detection_timing
    }

    perf <- attr(end, "realized_performance_log")
    attr(end, "realized_performance_log") <- NULL
    if (keep_performance_log_this_rep && !is.null(perf) && nrow(perf) > 0L) {
      pi <- pi + 1L
      performance[[pi]] <- core_relabel_rep(perf, rep_actual)
    }

    if (isTRUE(params$keep_detailed_selection_log) && nrow(end) > 0L) {
      t_selection <- tic()
      sli <- sli + 1L
      selection[[sli]] <- data.frame(
        period = rep.int(as.integer(yr), nrow(end)),
        rep_id = rep.int(as.integer(rep_actual), nrow(end)),
        herd_id = as.character(end$farmid),
        herdsize = as.integer(end$herdsize),
        is_dairy_herd = as.logical(ifelse(is.na(end$is_dairy_herd), FALSE, end$is_dairy_herd)),
        selected_by_classic_rotation = as.logical(ifelse(is.na(end$selected_by_rotation), FALSE, end$selected_by_rotation)),
        risk_filter_enabled = rep.int(isTRUE(params$enable_risk_filter), nrow(end)),
        risk_eligible_herd = as.logical(ifelse(is.na(end$risk_eligible_herd), TRUE, end$risk_eligible_herd)),
        risk_criteria_met_n = as.integer(ifelse(is.na(end$risk_criteria_met_n), 0L, end$risk_criteria_met_n)),
        risk_size_met = as.logical(end$risk_size_met),
        risk_animals_received_met = as.logical(end$risk_animals_received_met),
        risk_inbound_movements_met = as.logical(end$risk_inbound_movements_met),
        risk_supplier_herds_met = as.logical(end$risk_supplier_herds_met),
        risk_animals_received_prev = as.integer(ifelse(is.na(end$risk_animals_received_prev), 0L, end$risk_animals_received_prev)),
        risk_inbound_movements_prev = as.integer(ifelse(is.na(end$risk_inbound_movements_prev), 0L, end$risk_inbound_movements_prev)),
        risk_supplier_herds_prev = as.integer(ifelse(is.na(end$risk_supplier_herds_prev), 0L, end$risk_supplier_herds_prev)),
        bulk_milk_selected = as.logical(ifelse(is.na(end$bulk_milk_selected), FALSE, end$bulk_milk_selected)),
        selected_for_classic_testing = as.logical(ifelse(is.na(end$selected_for_serology), FALSE, end$selected_for_serology)),
        diagnostic_channel = as.character(ifelse(is.na(end$diagnostic_channel), "none", end$diagnostic_channel)),
        effectively_tested = as.logical(ifelse(is.na(end$diagnostic_tested_herd), FALSE, end$diagnostic_tested_herd)),
        stringsAsFactors = FALSE
      )
      add_timing("detailed_selection_log", yr, t_selection)
    }

    t_summary_end <- tic()
    si <- si + 1L
    summaries[[si]] <- core_relabel_rep(
      summary_table_one_rep_verified(
        end, yr, "end", params_rep,
        verify_reference = (as.integer(rep_actual) == 1L && as.integer(yr) == 1L)
      ),
      rep_actual
    )
    add_timing("end_of_year_summary", yr, t_summary_end)

    detected_h <- if (nrow(end) > 0L) {
      unique(as.integer(end$herd_idx[
        end$detected_slaughter_herd > 0L | end$retest_trp_TP_TP > 0L
      ]))
    } else integer(0)

    if (isTRUE(params$enable_repopulation) && length(detected_h) > 0L) {
      delay <- as.integer(params$repopulation_delay_years %||% 1L)
      rows <- match(detected_h, rep_template$herd_idx)
      return_period <- as.integer(yr + delay)
      detected_farmids <- as.character(rep_template$farmid[rows])
      repop_li <- repop_li + 1L
      repop_log_parts[[repop_li]] <- data.frame(
        rep_id = rep.int(as.integer(rep_actual), length(detected_h)),
        farmid = detected_farmids,
        detection_period = rep.int(as.integer(yr), length(detected_h)),
        return_period = rep.int(return_period, length(detected_h)),
        returned_within_horizon = rep.int(return_period <= Y, length(detected_h)),
        stringsAsFactors = FALSE
      )
      if (return_period <= Y) {
        repop_due_by_year[[return_period]] <- c(
          repop_due_by_year[[return_period]], detected_farmids
        )
      }
    }

    if (yr < Y) {
      state <- core_remove_herds(state, detected_h)

      t0 <- tic()
      state <- core_growth(state, reference, rep_template, params_rep, yr)
      add_timing("sparse_infection_growth", yr, t0)

      t0 <- tic()
      adv <- core_advance_one_year(
        state, reference, yr, age_demography,
        repetition_seed = params_rep$master_seed
      )
      state <- adv$state
      transition_events <- core_empty_events(H)
      transition_events$renewed <- adv$renewed
      add_timing("sparse_ageing", yr, t0)

      nextyr <- yr + 1L
      selected_year <- unname(movement_year_lookup[as.character(nextyr)])
      if (length(selected_year) == 0L || is.na(selected_year[[1L]])) {
        selected_year <- NA_character_
      }

      t0 <- tic()
      mov <- core_run_movements(
        state, reference, rep_template, mouvements_by_year,
        selected_year[[1L]], nextyr, params_rep
      )
      state <- mov$state
      mov$events$renewed <- as.integer(
        mov$events$renewed + transition_events$renewed
      )
      events <- mov$events
      add_timing("sparse_movements", yr, t0)

      # Repeuplement après mouvements.
      t_repop <- tic()
      if (isTRUE(params$enable_repopulation)) {
        due_farmids <- repop_due_by_year[[nextyr]]
        if (length(due_farmids) > 0L) {
          due_h <- match(due_farmids, rep_template$farmid)
          due_h <- due_h[!is.na(due_h)]
          if (length(due_h) > 0L) {
            state <- core_repopulate(state, due_h)
            events$risk_animals[due_h] <- 0L
            events$risk_moves[due_h] <- 0L
            events$risk_suppliers[due_h] <- 0L
            events$transported[due_h] <- 0L
            events$new_positive_import[due_h] <- 0L
            events$renewed[due_h] <- 0L
            events$movement_source_refill[due_h] <- 0L
            events$infected_destination_swap[due_h] <- 0L
          }
        }
      }
      add_timing("repopulation", nextyr, t_repop)

      t0 <- tic()
      current <- core_make_herd_data(
        rep_template, state, reference, nextyr, events,
        params_rep, use_age_slaughter
      )
      add_timing("sparse_start_of_year_aggregation", nextyr, t0)

      t_summary_begin <- tic()
      si <- si + 1L
      summaries[[si]] <- core_relabel_rep(
        summary_state_table_fast(current, nextyr, "begin", params_rep),
        rep_actual
      )
      add_timing("start_of_year_state_summary", nextyr, t_summary_begin)
    } else {
      state <- core_remove_herds(state, detected_h)
      t_final_aggregate <- tic()
      final_data <- core_make_herd_data(
        rep_template, state, reference, Y, core_empty_events(H),
        params_rep, use_age_slaughter
      )
      add_timing("final_state_aggregation", Y, t_final_aggregate)

      t_final_summary <- tic()
      si <- si + 1L
      summaries[[si]] <- core_relabel_rep(
        summary_state_table_fast(final_data, Y, "final", params_rep),
        rep_actual
      )
      add_timing("final_state_summary", Y, t_final_summary)
      final_data$rep_id <- rep.int(as.integer(rep_actual), nrow(final_data))
      final_check <- tibble::tibble(
        n_total_positive_gt_herdsize = sum(final_data$total_positive_anim > final_data$herdsize, na.rm = TRUE),
        n_herd_negative_with_positive_anim = sum(final_data$herd_positive == 0L & final_data$total_positive_anim > 0L, na.rm = TRUE),
        n_herd_positive_with_zero_positive_anim = sum(final_data$herd_positive == 1L & final_data$total_positive_anim == 0L, na.rm = TRUE),
        n_negative_values = sum(final_data$total_positive_anim < 0L | final_data$herdsize < 0L | final_data$transported_infected_anim < 0L, na.rm = TRUE),
        n_invalid_group_numbers = sum(final_data$group_num < 1L | final_data$group_num > as.integer(params$group_divisor), na.rm = TRUE)
      )
      # final_data is template[which(state$active), ], so one final row can never
      # duplicate another herd row. Uniqueness is a structural invariant of the
      # indexed herd template, not a stochastic property requiring count() 10,000 times.
      final_duplicates <- tibble::tibble(
        rep_id = integer(0), farmid = character(0), n = integer(0)
      )
      # The complete herd-level final table is not part of the public result and
      # used to be retained for every repetition only to compute the two compact
      # audits above. Release it immediately to keep RAM essentially independent
      # of repetitions x herds.
      final_data <- NULL
    }
  }

  repop_log <- if (repop_li > 0L) {
    tibble::as_tibble(data.table::rbindlist(
      repop_log_parts[seq_len(repop_li)], use.names = TRUE, fill = TRUE
    ))
  } else {
    tibble::tibble(
      rep_id = integer(0), farmid = character(0),
      detection_period = integer(0), return_period = integer(0),
      returned_within_horizon = logical(0)
    )
  }

  list(
    summaries = tibble::as_tibble(data.table::rbindlist(summaries, use.names = TRUE, fill = TRUE)),
    performance = if (pi > 0L) tibble::as_tibble(data.table::rbindlist(performance, use.names = TRUE, fill = TRUE)) else empty_realized_performance_log(),
    selection = if (sli > 0L) tibble::as_tibble(data.table::rbindlist(selection, use.names = TRUE, fill = TRUE)) else NULL,
    repopulation = repop_log,
    final_check = final_check,
    final_duplicates = final_duplicates,
    timing = if (length(timing) > 0L) tibble::as_tibble(data.table::rbindlist(timing, use.names = TRUE, fill = TRUE)) else tibble::tibble(
      rep_id = integer(0), phase = character(0), period = integer(0),
      timing_level = character(0), elapsed_seconds = numeric(0)
    )
  )
}


STATE_SUMMARY_COLUMNS <- c(
  "period", "stage", "rep_id", "diagnostic_pathway",
  "bulk_milk_enabled", "bulk_milk_program_mode", "test_strategy",
  "nb_herds", "nb_positive_herds", "nb_infected_herds_all",
  "total_positive_anim", "total_population_animals",
  "population_age_lt1", "population_age_1_2", "population_age_2_5",
  "population_age_5plus", "infected_age_lt1_total",
  "infected_age_1_2_total", "infected_age_2_5_total",
  "infected_age_5plus_total", "mean_age_months_population",
  "selected_group", "nb_dairy_herds",
  "nb_new_positive_herds_import", "transported_infected_anim"
)

core_bind_chunk_component <- function(rep_runs, component, empty = NULL) {
  parts <- lapply(rep_runs, `[[`, component)
  parts <- parts[!vapply(parts, function(x) is.null(x) || NROW(x) == 0L, logical(1))]
  if (length(parts) == 0L) {
    if (is.null(empty)) return(tibble::tibble())
    return(empty)
  }
  tibble::as_tibble(data.table::rbindlist(parts, use.names = TRUE, fill = TRUE))
}

core_run_rep_chunk <- function(rep_ids, prepared_static, params, movement_seq, slaughter_seq,
                               single_thread_worker = FALSE) {
  rep_ids <- as.integer(rep_ids)
  rep_ids <- rep_ids[is.finite(rep_ids) & rep_ids >= 1L]
  if (length(rep_ids) == 0L) stop("Internal error: empty repetition chunk.", call. = FALSE)

  old_dt_threads <- data.table::getDTthreads()
  if (isTRUE(single_thread_worker) && old_dt_threads != 1L) {
    data.table::setDTthreads(1L)
    on.exit(data.table::setDTthreads(old_dt_threads), add = TRUE)
  }

  runs <- vector("list", length(rep_ids))
  for (i in seq_along(rep_ids)) {
    runs[[i]] <- core_run_rep(
      prepared_static, params, rep_actual = rep_ids[[i]],
      movement_seq = movement_seq, slaughter_seq = slaughter_seq
    )
  }

  combined_summaries <- core_bind_chunk_component(runs, "summaries")
  annual_summaries <- combined_summaries[combined_summaries$stage == "end", , drop = FALSE]
  state_summaries <- combined_summaries[combined_summaries$stage != "end", , drop = FALSE]
  state_summaries <- state_summaries[, intersect(STATE_SUMMARY_COLUMNS, names(state_summaries)), drop = FALSE]
  combined_summaries <- NULL

  out <- list(
    annual_summaries = annual_summaries,
    state_summaries = state_summaries,
    performance = core_bind_chunk_component(runs, "performance", empty_realized_performance_log()),
    selection = {
      x <- core_bind_chunk_component(runs, "selection")
      if (nrow(x) == 0L) NULL else x
    },
    repopulation = core_bind_chunk_component(
      runs, "repopulation",
      tibble::tibble(
        rep_id = integer(0), farmid = character(0), detection_period = integer(0),
        return_period = integer(0), returned_within_horizon = logical(0)
      )
    ),
    final_check = core_bind_chunk_component(runs, "final_check"),
    final_duplicates = core_bind_chunk_component(
      runs, "final_duplicates",
      tibble::tibble(rep_id = integer(0), farmid = character(0), n = integer(0))
    ),
    timing = core_bind_chunk_component(
      runs, "timing",
      tibble::tibble(
        rep_id = integer(0), phase = character(0), period = integer(0),
        timing_level = character(0), elapsed_seconds = numeric(0)
      )
    )
  )
  rm(runs)
  out
}

bovine_rep_chunks <- function(n_rep, workers) {
  n_rep <- as.integer(n_rep)
  workers <- max(1L, as.integer(workers))
  configured <- suppressWarnings(as.integer(getOption("bovineSim.rep_chunk_size", NA_integer_)))
  if (is.finite(configured) && configured >= 10L) {
    chunk_size <- min(n_rep, configured)
  } else {
    # About eight chunks per worker gives useful load balancing while capping
    # intermediate memory. mclapply prescheduling still creates only workers
    # child processes, not one OS process per chunk.
    chunk_size <- as.integer(ceiling(n_rep / max(1L, workers * 8L)))
    chunk_size <- max(50L, min(250L, chunk_size))
    chunk_size <- min(n_rep, chunk_size)
  }
  ids <- seq_len(n_rep)
  split(ids, ceiling(ids / chunk_size))
}

run_rep_chunks <- function(prepared_static, params, movement_seq, slaughter_seq,
                           progress_callback = NULL) {
  dim_ok <- validate_simulation_dimensions(params$n_rep, params$n_years)
  R <- dim_ok$n_rep
  workers_requested <- suppressWarnings(as.integer(params$rep_workers %||% BOVINE_REP_WORKERS_DEFAULT))
  if (!is.finite(workers_requested) || workers_requested < 1L) workers_requested <- 1L
  workers <- bovine_resolve_rep_workers(params, R)
  chunks <- bovine_rep_chunks(R, workers)
  chunk_size_max <- max(vapply(chunks, length, integer(1)))

  progress <- function(frac, detail) {
    if (is.function(progress_callback)) progress_callback(max(0, min(1, frac)), detail)
    invisible(NULL)
  }

  if (workers <= 1L || length(chunks) <= 1L) {
    parts <- vector("list", length(chunks))
    done <- 0L
    progress(0, paste0("Sequential Monte Carlo — ", R, " repetitions"))
    for (i in seq_along(chunks)) {
      parts[[i]] <- core_run_rep_chunk(
        chunks[[i]], prepared_static, params, movement_seq, slaughter_seq,
        single_thread_worker = FALSE
      )
      done <- done + length(chunks[[i]])
      progress(done / R, paste0("Repetitions ", done, "/", R))
      if (R >= 1000L && (i %% 4L) == 0L) gc(verbose = FALSE)
    }
    backend <- "sequential"
  } else {
    progress(
      0,
      paste0("Parallel Monte Carlo — ", R, " repetitions on ", workers, " fork workers")
    )
    # mc.set.seed=FALSE is deliberate: every repetition resets all scientific RNG
    # streams from master_seed + rep_actual. Therefore worker scheduling cannot
    # alter simulated values.
    parts <- parallel::mclapply(
      chunks,
      FUN = function(ids) {
        tryCatch(
          list(
            ok = TRUE,
            value = core_run_rep_chunk(
              ids, prepared_static, params, movement_seq, slaughter_seq,
              single_thread_worker = TRUE
            ),
            reps = c(min(ids), max(ids))
          ),
          error = function(e) list(
            ok = FALSE,
            error = conditionMessage(e),
            reps = c(min(ids), max(ids))
          )
        )
      },
      mc.cores = workers,
      mc.preschedule = TRUE,
      mc.set.seed = FALSE,
      mc.cleanup = TRUE
    )
    failed <- which(!vapply(parts, function(x) isTRUE(x$ok), logical(1)))
    if (length(failed) > 0L) {
      f <- parts[[failed[[1L]]]]
      stop(
        paste0(
          "Parallel repetition block ", f$reps[[1L]], "-", f$reps[[2L]],
          " failed: ", f$error
        ),
        call. = FALSE
      )
    }
    parts <- lapply(parts, `[[`, "value")
    progress(1, paste0("Parallel Monte Carlo completed — ", R, " repetitions"))
    backend <- "fork_mclapply"
  }

  attr(parts, "execution_info") <- tibble::tibble(
    repetitions = R,
    workers_requested = workers_requested,
    workers_used = workers,
    backend = backend,
    chunks = length(chunks),
    max_repetitions_per_chunk = chunk_size_max,
    data_table_threads_parent = data.table::getDTthreads(),
    data_table_threads_per_parallel_worker = if (workers > 1L) 1L else data.table::getDTthreads()
  )
  parts
}

core_finalize_results <- function(rep_runs, prepared_static, params, movement_seq, slaughter_seq) {
  Y <- as.integer(params$n_years)
  R <- as.integer(params$n_rep)
  tub <- prepared_static$tub

  annual_summaries <- tibble::as_tibble(data.table::rbindlist(
    lapply(rep_runs, `[[`, "annual_summaries"), use.names = TRUE, fill = TRUE
  ))
  for (i in seq_along(rep_runs)) rep_runs[[i]]$annual_summaries <- NULL

  state_summaries <- tibble::as_tibble(data.table::rbindlist(
    lapply(rep_runs, `[[`, "state_summaries"), use.names = TRUE, fill = TRUE
  ))
  for (i in seq_along(rep_runs)) rep_runs[[i]]$state_summaries <- NULL

  realized_performance <- tibble::as_tibble(data.table::rbindlist(
    lapply(rep_runs, `[[`, "performance"), use.names = TRUE, fill = TRUE
  ))
  for (i in seq_along(rep_runs)) rep_runs[[i]]$performance <- NULL

  timing_profile <- tibble::as_tibble(data.table::rbindlist(
    lapply(rep_runs, `[[`, "timing"), use.names = TRUE, fill = TRUE
  ))
  for (i in seq_along(rep_runs)) rep_runs[[i]]$timing <- NULL

  final_checks <- tibble::as_tibble(data.table::rbindlist(
    lapply(rep_runs, `[[`, "final_check"), use.names = TRUE, fill = TRUE
  ))
  for (i in seq_along(rep_runs)) rep_runs[[i]]$final_check <- NULL

  duplicate_check <- tibble::as_tibble(data.table::rbindlist(
    lapply(rep_runs, `[[`, "final_duplicates"), use.names = TRUE, fill = TRUE
  ))
  for (i in seq_along(rep_runs)) rep_runs[[i]]$final_duplicates <- NULL

  repopulation_log <- tibble::as_tibble(data.table::rbindlist(
    lapply(rep_runs, `[[`, "repopulation"), use.names = TRUE, fill = TRUE
  ))
  for (i in seq_along(rep_runs)) rep_runs[[i]]$repopulation <- NULL

  selection_parts <- lapply(rep_runs, `[[`, "selection")
  selection_parts <- selection_parts[!vapply(selection_parts, is.null, logical(1))]
  for (i in seq_along(rep_runs)) rep_runs[[i]]$selection <- NULL
  rep_runs <- NULL
  if (R >= 1000L) gc(verbose = FALSE)

  selection_log <- if (length(selection_parts) > 0L) {
    tibble::as_tibble(data.table::rbindlist(selection_parts, use.names = TRUE, fill = TRUE))
  } else {
    data.frame(
      period = integer(0), rep_id = integer(0), herd_id = character(0),
      herdsize = integer(0), is_dairy_herd = logical(0),
      selected_by_classic_rotation = logical(0), risk_filter_enabled = logical(0),
      risk_eligible_herd = logical(0), risk_criteria_met_n = integer(0),
      risk_size_met = logical(0), risk_animals_received_met = logical(0),
      risk_inbound_movements_met = logical(0), risk_supplier_herds_met = logical(0),
      risk_animals_received_prev = integer(0), risk_inbound_movements_prev = integer(0),
      risk_supplier_herds_prev = integer(0), bulk_milk_selected = logical(0),
      selected_for_classic_testing = logical(0), diagnostic_channel = character(0),
      effectively_tested = logical(0), stringsAsFactors = FALSE
    )
  }

  if (nrow(repopulation_log) == 0L) {
    repopulation_log <- tibble::tibble(
      rep_id = integer(0), farmid = character(0),
      detection_period = integer(0), return_period = integer(0),
      returned_within_horizon = logical(0)
    )
  }

  annual_block_counts <- annual_summaries %>% count(period, stage, name = "n_rows")
  state_block_counts <- state_summaries %>% count(period, stage, name = "n_rows")
  if (nrow(annual_block_counts) != Y || any(annual_block_counts$n_rows != R) ||
      any(annual_block_counts$stage != "end") ||
      anyDuplicated(annual_summaries[c("period", "stage", "rep_id")]) > 0L) {
    stop("Internal core error: annual end-of-year summaries are incomplete or duplicated.", call. = FALSE)
  }
  if (nrow(state_block_counts) != (Y + 1L) || any(state_block_counts$n_rows != R) ||
      any(!(state_block_counts$stage %in% c("begin", "final"))) ||
      anyDuplicated(state_summaries[c("period", "stage", "rep_id")]) > 0L) {
    stop("Internal core error: epidemiological state summaries are incomplete or duplicated.", call. = FALSE)
  }

  if (nrow(realized_performance) > 0L) {
    if (anyDuplicated(realized_performance[c(
      "period", "rep_id", "component", "age_class"
    )]) > 0L) {
      stop("Internal error: duplicates in the log of simulated Se/Sp values.", call. = FALSE)
    }
    if (any(
      !is.finite(realized_performance$sensitivity) |
        !is.finite(realized_performance$specificity) |
        realized_performance$sensitivity < 0 |
        realized_performance$sensitivity > 1 |
        realized_performance$specificity < 0 |
        realized_performance$specificity > 1
    )) {
      stop("Internal error: simulated Se/Sp values outside [0,1].", call. = FALSE)
    }
  }

  annual_summaries <- add_costs_to_summaries(annual_summaries, params)

  check_summary <- if (nrow(final_checks) > 0L) {
    final_checks %>% summarise(
      n_total_positive_gt_herdsize = sum(n_total_positive_gt_herdsize, na.rm = TRUE),
      n_herd_negative_with_positive_anim = sum(n_herd_negative_with_positive_anim, na.rm = TRUE),
      n_herd_positive_with_zero_positive_anim = sum(n_herd_positive_with_zero_positive_anim, na.rm = TRUE),
      n_negative_values = sum(n_negative_values, na.rm = TRUE),
      n_invalid_group_numbers = sum(n_invalid_group_numbers, na.rm = TRUE)
    )
  } else {
    tibble::tibble(
      n_total_positive_gt_herdsize = 0L,
      n_herd_negative_with_positive_anim = 0L,
      n_herd_positive_with_zero_positive_anim = 0L,
      n_negative_values = 0L,
      n_invalid_group_numbers = 0L
    )
  }

  slaughter_records <- dplyr::bind_rows(prepared_static$slaughter_by_year)
  slaughter_cap_audit <- if (nrow(slaughter_records) > 0L) {
    cap_dat <- slaughter_records %>%
      left_join(tub %>% select(herd_idx, herdsize), by = "herd_idx") %>%
      mutate(
        raw = pmax(0, as.numeric(slaughter_total_input_raw)),
        herd_n = pmax(0, as.numeric(herdsize)),
        excess_total_cap = pmax(0, raw - herd_n),
        retained_total_cap = pmin(raw, herd_n)
      )
    raw_sum <- sum(cap_dat$raw, na.rm = TRUE)
    tibble::tibble(
      n_historical_slaughter_herd_years_raw_gt_current_herdsize = as.integer(sum(cap_dat$raw > cap_dat$herd_n, na.rm = TRUE)),
      total_historical_slaughter_cattle_above_current_herdsize = as.numeric(sum(cap_dat$excess_total_cap, na.rm = TRUE)),
      total_historical_slaughter_cattle_after_total_herdsize_cap_upper_bound = as.numeric(sum(cap_dat$retained_total_cap, na.rm = TRUE)),
      proportion_historical_slaughter_input_retained_by_total_herdsize_cap_upper_bound = if (raw_sum > 0) {
        as.numeric(sum(cap_dat$retained_total_cap, na.rm = TRUE) / raw_sum)
      } else NA_real_
    )
  } else {
    tibble::tibble(
      n_historical_slaughter_herd_years_raw_gt_current_herdsize = 0L,
      total_historical_slaughter_cattle_above_current_herdsize = 0,
      total_historical_slaughter_cattle_after_total_herdsize_cap_upper_bound = 0,
      proportion_historical_slaughter_input_retained_by_total_herdsize_cap_upper_bound = NA_real_
    )
  }
  slaughter_input_check <- tibble(
    n_herds_model_population = nrow(tub),
    total_model_population_animals = sum(tub$herdsize, na.rm = TRUE),
    n_slaughter_records_after_herd_year_consolidation = nrow(slaughter_records),
    n_slaughter_years_available_for_sampling = length(prepared_static$slaughter_by_year),
    total_slaughter_input_raw_all_historical_years = if (nrow(slaughter_records) > 0L) {
      sum(slaughter_records$slaughter_total_input_raw, na.rm = TRUE)
    } else 0
  ) %>%
    bind_cols(slaughter_cap_audit) %>%
    bind_cols(prepared_static$slaughter_match_metrics)


  if (nrow(duplicate_check) == 0L) {
    duplicate_check <- tibble::tibble(
      rep_id = integer(0), farmid = character(0), n = integer(0)
    )
  }

  rotation_check <- annual_summaries %>%
    transmute(
      period, rep_id, selected_group,
      expected_group = ((period - 1L) %% as.integer(params$group_divisor)) + 1L,
      nb_herds, nb_classic_eligible_herds, nb_herds_selected_rotation,
      proportion_herds_selected_rotation = if_else(
        nb_classic_eligible_herds > 0,
        nb_herds_selected_rotation / nb_classic_eligible_herds, 0
      ),
      nb_herds_selected, proportion_herds_selected,
      nb_herds_tested, proportion_herds_tested,
      group_rotation_ok = is.na(selected_group) | selected_group == expected_group,
      target_initial_proportion = if_else(
        is.na(selected_group), 0, 1 / as.integer(params$group_divisor)
      )
    )

  summary_quantiles <- state_summaries %>%
    mutate(
      state_step = if_else(stage == "final", Y, as.integer(period) - 1L),
      state_label = if_else(
        stage == "final", paste0("After surveillance Y", Y),
        if_else(
          as.integer(period) == 1L, "Initial state",
          paste0("Start Y", as.integer(period))
        )
      )
    ) %>%
    group_by(state_step, state_label) %>%
    summarise(
      across(
        c(nb_positive_herds, total_positive_anim, nb_new_positive_herds_import,
          transported_infected_anim),
        list(
          median = median,
          p25 = ~quantile(.x, 0.25),
          p75 = ~quantile(.x, 0.75)
        ),
        .names = "{.col}_{.fn}"
      ),
      .groups = "drop"
    )

  annual_outputs <- annual_outputs_table(annual_summaries)
  internal_checks <- make_internal_checks_table(annual_summaries)

  if (isTRUE(params$keep_detailed_selection_log)) {
    selection_checks <- tibble::tibble(
      controle = c(
        "Selection: no herd tested simultaneously by serum and bulk milk",
        "Selection: every bulk-milk herd is dairy",
        "Selection: every conventionally tested herd belongs to the annual rotation group",
        "Selection: every conventionally tested herd meets the active risk filter",
        "Selection: every bulk-milk herd meets the active risk filter",
        "Selection: no dairy herd receives conventional testing in combined mode",
        "Selection: no conventional testing in bulk-milk-only mode",
        "Selection: no conventional rotation in bulk-milk-only mode"
      ),
      n_ecarts = c(
        sum(selection_log$bulk_milk_selected & selection_log$selected_for_classic_testing, na.rm = TRUE),
        sum(selection_log$bulk_milk_selected & !selection_log$is_dairy_herd, na.rm = TRUE),
        sum(selection_log$selected_for_classic_testing & !selection_log$selected_by_classic_rotation, na.rm = TRUE),
        sum(selection_log$selected_for_classic_testing & !selection_log$risk_eligible_herd, na.rm = TRUE),
        sum(selection_log$bulk_milk_selected & !selection_log$risk_eligible_herd, na.rm = TRUE),
        if (isTRUE(params$enable_bulk_milk) &&
            identical(resolve_bulk_milk_program_mode(params), "combined")) {
          sum(selection_log$selected_for_classic_testing & selection_log$is_dairy_herd, na.rm = TRUE)
        } else 0L,
        if (isTRUE(params$enable_bulk_milk) &&
            identical(resolve_bulk_milk_program_mode(params), "bulk_only")) {
          sum(selection_log$selected_for_classic_testing, na.rm = TRUE)
        } else 0L,
        if (isTRUE(params$enable_bulk_milk) &&
            identical(resolve_bulk_milk_program_mode(params), "bulk_only")) {
          sum(selection_log$selected_by_classic_rotation, na.rm = TRUE)
        } else 0L
      )
    ) %>% mutate(ok = n_ecarts == 0L)
    internal_checks <- dplyr::bind_rows(internal_checks, selection_checks)
  } else {
    internal_checks <- dplyr::bind_rows(
      internal_checks,
      tibble::tibble(
        controle = "Detailed selection log: disabled in fast mode",
        n_ecarts = 0L,
        ok = TRUE
      )
    )
  }

  performance_log_limit <- suppressWarnings(as.integer(params$performance_log_max_reps %||% 1000L))
  if (!is.finite(performance_log_limit) || performance_log_limit < 0L) performance_log_limit <- 0L
  performance_log_info <- tibble::tibble(
    total_simulation_repetitions = R,
    detailed_performance_repetitions_retained = min(R, performance_log_limit),
    detailed_performance_log_complete = R <= performance_log_limit
  )

  turnover_fit <- prepared_static$healthy_reference$demographic_calibration
  demographic_turnover <- tibble::tibble(
    completed_age_year = 0:15,
    initial_inventory_count_age15plus_pooled = as.numeric(turnover_fit$observed_by_age_year),
    monotone_fitted_count = as.numeric(turnover_fit$fitted_by_age_year),
    annual_exit_probability = as.numeric(turnover_fit$annual_exit_probability),
    calibration_method = rep.int(as.character(turnover_fit$method), 16L),
    reference_master_seed = rep.int(as.integer(params$master_seed), 16L)
  )

  age_demography_annual <- state_summaries %>%
    filter(stage == "begin") %>%
    group_by(period) %>%
    summarise(
      total_population_mean = mean(total_population_animals, na.rm = TRUE),
      total_population_median = median(total_population_animals, na.rm = TRUE),
      total_age_lt1_mean = mean(population_age_lt1, na.rm = TRUE),
      total_age_1_2_mean = mean(population_age_1_2, na.rm = TRUE),
      total_age_2_5_mean = mean(population_age_2_5, na.rm = TRUE),
      total_age_5plus_mean = mean(population_age_5plus, na.rm = TRUE),
      infected_age_lt1_mean = mean(infected_age_lt1_total, na.rm = TRUE),
      infected_age_1_2_mean = mean(infected_age_1_2_total, na.rm = TRUE),
      infected_age_2_5_mean = mean(infected_age_2_5_total, na.rm = TRUE),
      infected_age_5plus_mean = mean(infected_age_5plus_total, na.rm = TRUE),
      mean_age_months_population = mean(mean_age_months_population, na.rm = TRUE),
      .groups = "drop"
    )

  if (any(!internal_checks$ok)) {
    stop("An aggregated internal check failed. The simulation has been stopped.", call. = FALSE)
  }

  list(
    annual_summaries = annual_summaries,
    state_summaries = state_summaries,
    annual_outputs = annual_outputs,
    summary_quantiles = summary_quantiles,
    check_summary = check_summary,
    slaughter_input_check = slaughter_input_check,
    movement_input_check = prepared_static$movement_input_check,
    dairy_input_check = prepared_static$dairy_input_check,
    dairy_herds_used = tub %>%
      transmute(
        herd_id = farmid,
        herd_category = coalesce(as.character(herd_category), ""),
        is_dairy_herd = as.logical(is_dairy_herd)
      ) %>% arrange(herd_id),
    dairy_unmatched_ids = prepared_static$dairy_unmatched_ids,
    internal_checks = internal_checks,
    age_demography_annual = age_demography_annual,
    demographic_turnover = demographic_turnover,
    rotation_check = rotation_check,
    duplicate_check = duplicate_check,
    movement_year_sequence = movement_seq,
    slaughter_year_sequence = slaughter_seq,
    selection_log = if (nrow(selection_log) > 0L) {
      selection_log[
        order(selection_log$period, selection_log$rep_id, selection_log$herd_id),
        , drop = FALSE
      ]
    } else selection_log,
    repopulation_log = repopulation_log %>%
      arrange(detection_period, return_period, rep_id, farmid),
    realized_performance = realized_performance %>%
      arrange(period, rep_id, component, age_class),
    performance_log_info = performance_log_info,
    timing_profile = timing_profile,
    params = params
  )
}


prepare_movement_engine <- function(mouvements_raw, tub) {
  mouvements <- prepare_movements(mouvements_raw)
  mouv_dt <- data.table::as.data.table(mouvements)
  if (!("herd_idx" %in% names(tub))) {
    stop("Internal error: herd_idx missing during movement preparation.", call. = FALSE)
  }
  model_ids <- as.character(tub$farmid)
  herd_sizes <- as.integer(tub$herdsize)
  model_index <- as.integer(tub$herd_idx)

  src_pos <- match(as.character(mouv_dt$provenance), model_ids)
  dst_pos <- match(as.character(mouv_dt$farmid), model_ids)
  src_ok <- !is.na(src_pos)
  dst_ok <- !is.na(dst_pos)
  both_ok <- src_ok & dst_ok

  src_size <- rep(NA_integer_, nrow(mouv_dt))
  dst_size <- rep(NA_integer_, nrow(mouv_dt))
  src_size[src_ok] <- herd_sizes[src_pos[src_ok]]
  dst_size[dst_ok] <- herd_sizes[dst_pos[dst_ok]]

  duplicate_route_year <- mouv_dt[, .N, by = .(provenance, farmid, year)][, sum(pmax(0L, N - 1L))]

  sim_raw <- data.table::data.table(
    year = as.character(mouv_dt$year[both_ok]),
    source_idx = model_index[src_pos[both_ok]],
    destination_idx = model_index[dst_pos[both_ok]],
    n = as.numeric(mouv_dt$n[both_ok]),
    movement_records = 1L
  )
  if (nrow(sim_raw) == 0L) {
    stop(
      "No valid movement route connects two herds present in the simulated population after exclusions. Check source_herd_id and destination_herd_id.",
      call. = FALSE
    )
  }
  if (any(!is.finite(sim_raw$n) | sim_raw$n <= 0)) {
    stop("Internal error: invalid annual movement volume after matching.", call. = FALSE)
  }

  # Chaque ligne du fichier est un mouvement réel. Plusieurs mouvements peuvent
  # légitimement avoir la même source, destination, année et le même nombre d'animaux.
  # Comme le moteur annuel ne dispose pas d'une chronologie intra-annuelle, leurs
  # volumes sont additionnés pour la propagation sur cette route annuelle; aucune
  # ligne n'est supprimée comme « doublon ». movement_records conserve le nombre
  # exact d'enregistrements afin que le critère de risque « nombre de mouvements »
  # compte bien les événements séparés.
  sim_dt <- sim_raw[, .(
    n = sum(as.numeric(n), na.rm = TRUE),
    movement_records = as.integer(sum(as.integer(movement_records), na.rm = TRUE))
  ), by = .(year, source_idx, destination_idx)]

  source_year_totals <- sim_dt[, .(total_moved = sum(n, na.rm = TRUE)), by = .(source_idx, year)]
  sy_pos <- match(source_year_totals$source_idx, model_index)
  sy_size <- herd_sizes[sy_pos]

  metrics <- tibble::tibble(
    n_movement_rows_valid_after_cleaning = as.integer(nrow(mouv_dt)),
    n_movement_routes_after_consolidation = as.integer(nrow(sim_dt)),
    n_movement_duplicate_route_year_rows = as.integer(duplicate_route_year),
    n_movement_unique_sources = as.integer(data.table::uniqueN(mouv_dt$provenance)),
    n_movement_unique_destinations = as.integer(data.table::uniqueN(mouv_dt$farmid)),
    n_movement_rows_source_in_model_population = as.integer(sum(src_ok)),
    n_movement_rows_destination_in_model_population = as.integer(sum(dst_ok)),
    n_movement_rows_both_herds_in_model_population = as.integer(sum(both_ok)),
    n_movement_rows_source_not_in_model_population = as.integer(sum(!src_ok)),
    n_movement_rows_destination_not_in_model_population = as.integer(sum(!dst_ok)),
    n_movement_rows_n_gt_source_herdsize = as.integer(sum(src_ok & as.numeric(mouv_dt$n) > src_size)),
    n_movement_rows_n_gt_destination_herdsize = as.integer(sum(dst_ok & as.numeric(mouv_dt$n) > dst_size)),
    n_source_year_totals_gt_source_herdsize = as.integer(sum(!is.na(sy_size) & source_year_totals$total_moved > sy_size))
  )

  data.table::setorder(sim_dt, year, source_idx, destination_idx)
  list(
    mouvements_by_year = split_movements_by_year(sim_dt),
    movement_input_check = metrics
  )
}



historical_year_sequence_by_rep <- function(periods, n_rep, master_seed, available_years, component) {
  periods <- as.integer(periods)
  n_rep <- as.integer(n_rep)
  years <- sort(unique(as.character(available_years)))

  if (length(periods) == 0L || n_rep < 1L) {
    out <- tibble::tibble(
      rep_id = integer(0), period = integer(0), selected_year = character(0)
    )
    attr(out, "rep_period_lookup") <- list()
    return(out)
  }

  n_periods <- length(periods)
  selected_all <- rep.int(NA_character_, n_rep * n_periods)
  lookup <- vector("list", n_rep)
  for (rep_i in seq_len(n_rep)) {
    if (length(years) == 0L) {
      selected <- rep.int(NA_character_, n_periods)
    } else {
      # Independent, deterministic bootstrap path for each Monte Carlo repetition.
      # Keeping rep_id in the seed preserves reproducibility and ensures that adding
      # extra repetitions does not alter the historical paths of earlier repetitions.
      set.seed(core_seed(master_seed, rep_i, 0L, component))
      selected <- sample(years, n_periods, replace = TRUE)
    }
    rows <- ((rep_i - 1L) * n_periods + 1L):(rep_i * n_periods)
    selected_all[rows] <- as.character(selected)
    lookup[[rep_i]] <- setNames(as.character(selected), as.character(periods))
  }

  out <- tibble::tibble(
    rep_id = rep(seq_len(n_rep), each = n_periods),
    period = rep(periods, times = n_rep),
    selected_year = selected_all
  )
  attr(out, "rep_period_lookup") <- lookup
  out
}

historical_year_lookup_for_rep <- function(sequence, rep_id) {
  rep_id <- as.integer(rep_id)
  lookup <- attr(sequence, "rep_period_lookup", exact = TRUE)
  if (is.list(lookup) && length(lookup) >= rep_id && rep_id >= 1L && !is.null(lookup[[rep_id]])) {
    return(lookup[[rep_id]])
  }
  if (nrow(sequence) == 0L) return(setNames(character(0), character(0)))
  if (!("rep_id" %in% names(sequence))) {
    stop("Internal error: historical-year sequence is missing rep_id.", call. = FALSE)
  }
  z <- sequence[as.integer(sequence$rep_id) == rep_id, , drop = FALSE]
  setNames(as.character(z$selected_year), as.character(z$period))
}

historical_year_sequence_subset <- function(sequence, periods) {
  periods <- as.integer(periods)
  if (length(periods) == 0L || nrow(sequence) == 0L) {
    out <- tibble::tibble(
      rep_id = integer(0), period = integer(0), selected_year = character(0)
    )
    attr(out, "rep_period_lookup") <- list()
    return(out)
  }

  out <- sequence[as.integer(sequence$period) %in% periods,
                  c("rep_id", "period", "selected_year"), drop = FALSE]
  out <- tibble::as_tibble(out)
  if (nrow(out) > 0L) {
    out <- out[order(out$rep_id, out$period), , drop = FALSE]
  }

  max_rep <- if (nrow(sequence) > 0L) max(as.integer(sequence$rep_id), na.rm = TRUE) else 0L
  lookup <- if (is.finite(max_rep) && max_rep > 0L) vector("list", max_rep) else list()
  if (length(lookup) > 0L) {
    for (rep_i in seq_along(lookup)) {
      z <- out[as.integer(out$rep_id) == rep_i, , drop = FALSE]
      lookup[[rep_i]] <- setNames(as.character(z$selected_year), as.character(z$period))
    }
  }
  attr(out, "rep_period_lookup") <- lookup
  out
}

joint_historical_year_sequences <- function(n_years, n_rep, master_seed,
                                            movement_years,
                                            slaughter_years = character(0),
                                            consider_slaughter = FALSE,
                                            use_movements = TRUE) {
  n_years <- as.integer(n_years)
  n_rep <- as.integer(n_rep)

  movement_years <- sort(unique(as.character(movement_years)))
  movement_years <- movement_years[!is.na(movement_years) & nzchar(movement_years)]
  slaughter_years <- sort(unique(as.character(slaughter_years)))
  slaughter_years <- slaughter_years[!is.na(slaughter_years) & nzchar(slaughter_years)]

  if (n_years < 1L || n_rep < 1L) {
    empty <- tibble::tibble(
      rep_id = integer(0), period = integer(0), selected_year = character(0)
    )
    attr(empty, "rep_period_lookup") <- list()
    return(list(
      movement = empty,
      slaughter = empty,
      shared = empty,
      available_joint_years = character(0)
    ))
  }

  if (!isTRUE(use_movements)) {
    if (isTRUE(consider_slaughter)) {
      stop("Slaughterhouse surveillance cannot be combined with disabled herd movements in the current model.", call. = FALSE)
    }
    empty <- tibble::tibble(
      rep_id = integer(0), period = integer(0), selected_year = character(0)
    )
    attr(empty, "rep_period_lookup") <- list()
    return(list(
      movement = empty,
      slaughter = empty,
      shared = empty,
      available_joint_years = character(0)
    ))
  }

  if (length(movement_years) == 0L) {
    stop("No historical movement year is available for resampling.", call. = FALSE)
  }

  if (isTRUE(consider_slaughter)) {
    if (length(slaughter_years) == 0L) {
      stop("No historical slaughterhouse year is available for joint resampling.", call. = FALSE)
    }

    # Joint annual bootstrap:
    # one historical calendar year is sampled with replacement for each
    # Monte Carlo repetition x surveillance year, from the intersection of
    # movement and slaughterhouse years.
    #
    # At year 1, the selected historical movement year is used only to calculate
    # baseline movement-risk indicators from the uploaded movement and population
    # files; no infection is propagated through those historical movements before
    # the first surveillance round. The same selected year is used for year-1
    # slaughterhouse surveillance.
    #
    # From year 2 onward, the selected historical year supplies both the movement
    # interval immediately preceding surveillance and the slaughterhouse records
    # used at that surveillance round. This preserves same-year dependence while
    # deliberately not imposing historical chronological ordering or trend on
    # future simulated years.
    joint_years <- sort(intersect(movement_years, slaughter_years))
    if (length(joint_years) == 0L) {
      stop(
        paste0(
          "Joint historical-year resampling requires at least one calendar year ",
          "present in both the movement and slaughterhouse inputs. No common year was found."
        ),
        call. = FALSE
      )
    }

    shared <- historical_year_sequence_by_rep(
      periods = seq_len(n_years),
      n_rep = n_rep,
      master_seed = master_seed,
      available_years = joint_years,
      component = 4L
    )
    # Keep period 1 in the movement sequence because it is required to derive
    # baseline risk eligibility. Biological movement propagation still occurs
    # only after surveillance and therefore starts with the transition to year 2.
    movement <- historical_year_sequence_subset(shared, seq_len(n_years))
    slaughter <- historical_year_sequence_subset(shared, seq_len(n_years))

    return(list(
      movement = movement,
      slaughter = slaughter,
      shared = shared,
      available_joint_years = joint_years
    ))
  }

  # Without slaughterhouse surveillance there is no second historical series
  # to align. Movement years are sampled with replacement from all usable
  # movement years. Period 1 supplies baseline risk indicators only. From period
  # 2 onward, the selected year also supplies the simulated movement interval
  # immediately preceding surveillance.
  movement <- historical_year_sequence_by_rep(
    periods = seq_len(n_years),
    n_rep = n_rep,
    master_seed = master_seed,
    available_years = movement_years,
    component = 4L
  )
  empty <- tibble::tibble(
    rep_id = integer(0), period = integer(0), selected_year = character(0)
  )
  attr(empty, "rep_period_lookup") <- list()

  list(
    movement = movement,
    slaughter = empty,
    shared = movement,
    available_joint_years = movement_years
  )
}

summary_state_table_fast <- function(data, period, stage, params) {
  period_value <- as.integer(period)
  stage_value <- as.character(stage)
  n_rep <- as.integer(params$n_rep)

  if (nrow(data) > 0L) {
    dt <- data.table::as.data.table(data)
    out <- dt[, .(
      nb_herds = .N,
      nb_positive_herds = as.integer(sum(herd_positive, na.rm = TRUE)),
      nb_infected_herds_all = as.integer(sum(herd_positive == 1L, na.rm = TRUE)),
      total_positive_anim = as.numeric(sum(total_positive_anim, na.rm = TRUE)),
      total_population_animals = as.numeric(sum(herdsize, na.rm = TRUE)),
      population_age_lt1 = as.numeric(sum(population_lt1, na.rm = TRUE)),
      population_age_1_2 = as.numeric(sum(population_age1_2, na.rm = TRUE)),
      population_age_2_5 = as.numeric(sum(population_age2_5, na.rm = TRUE)),
      population_age_5plus = as.numeric(sum(population_age5plus, na.rm = TRUE)),
      infected_age_lt1_total = as.numeric(sum(infected_age_lt1, na.rm = TRUE)),
      infected_age_1_2_total = as.numeric(sum(infected_age_age1_2, na.rm = TRUE)),
      infected_age_2_5_total = as.numeric(sum(infected_age_age2_5, na.rm = TRUE)),
      infected_age_5plus_total = as.numeric(sum(infected_age_age5plus, na.rm = TRUE)),
      mean_age_months_population = {
        den <- sum(herdsize, na.rm = TRUE)
        if (den > 0) sum(mean_age_months * herdsize, na.rm = TRUE) / den else NA_real_
      },
      nb_dairy_herds = as.integer(sum(!is.na(is_dairy_herd) & is_dairy_herd, na.rm = TRUE)),
      nb_new_positive_herds_import = as.integer(sum(new_positive_herd_import, na.rm = TRUE)),
      transported_infected_anim = as.numeric(sum(transported_infected_anim, na.rm = TRUE))
    ), by = rep_id]
  } else {
    out <- data.table::data.table(
      rep_id = integer(0),
      nb_herds = integer(0),
      nb_positive_herds = integer(0),
      nb_infected_herds_all = integer(0),
      total_positive_anim = numeric(0),
      total_population_animals = numeric(0),
      population_age_lt1 = numeric(0),
      population_age_1_2 = numeric(0),
      population_age_2_5 = numeric(0),
      population_age_5plus = numeric(0),
      infected_age_lt1_total = numeric(0),
      infected_age_1_2_total = numeric(0),
      infected_age_2_5_total = numeric(0),
      infected_age_5plus_total = numeric(0),
      mean_age_months_population = numeric(0),
      nb_dairy_herds = integer(0),
      nb_new_positive_herds_import = integer(0),
      transported_infected_anim = numeric(0)
    )
  }

  reps <- data.table::data.table(rep_id = seq_len(n_rep))
  out <- merge(reps, out, by = "rep_id", all.x = TRUE, sort = FALSE)
  count_cols <- setdiff(
    names(out),
    c("rep_id", "mean_age_months_population")
  )
  for (nm in count_cols) {
    idx_na <- which(is.na(out[[nm]]))
    if (length(idx_na) > 0L) {
      zero_value <- if (is.integer(out[[nm]])) 0L else 0
      data.table::set(out, idx_na, nm, zero_value)
    }
  }
  out[, `:=`(
    period = period_value,
    stage = stage_value,
    diagnostic_pathway = as.character(params$diagnostic_pathway %||% "individual"),
    bulk_milk_enabled = isTRUE(params$enable_bulk_milk),
    bulk_milk_program_mode = if (isTRUE(params$enable_bulk_milk)) {
      resolve_bulk_milk_program_mode(params)
    } else "not_used",
    test_strategy = if (identical(params$diagnostic_pathway %||% "individual", "individual")) {
      as.character(params$test_strategy %||% "series")
    } else "series",
    selected_group = NA_integer_
  )]
  data.table::setcolorder(
    out,
    c(
      "period", "stage", "rep_id", "diagnostic_pathway",
      "bulk_milk_enabled", "bulk_milk_program_mode", "test_strategy",
      "nb_herds", "nb_positive_herds", "nb_infected_herds_all",
      "total_positive_anim", "total_population_animals",
      "population_age_lt1", "population_age_1_2", "population_age_2_5",
      "population_age_5plus", "infected_age_lt1_total",
      "infected_age_1_2_total", "infected_age_2_5_total",
      "infected_age_5plus_total", "mean_age_months_population",
      "selected_group", "nb_dairy_herds",
      "nb_new_positive_herds_import", "transported_infected_anim"
    )
  )
  tibble::as_tibble(out)
}

summary_table <- function(data, period, stage, params) {
  period_value <- as.integer(period)
  stage_value <- as.character(stage)
  is_end_stage <- identical(stage_value, "end")
  classic_enabled <- classic_testing_enabled(params)
  selected_group_value <- if (is_end_stage && classic_enabled) {
    ((period_value - 1L) %% as.integer(params$group_divisor)) + 1L
  } else {
    NA_integer_
  }

  # Row-level economic audit flags/quantities are computed BEFORE summarise().
  # This is intentional: dplyr::summarise() makes newly created summary names
  # available to later expressions. Reusing names such as
  # final_diag_true_detection_herd or detected_slaughter_herd later in the same
  # summarise() can therefore replace the original herd-level vectors by scalars.
  # These private helper columns preserve the herd-level values unambiguously.
  data <- data %>%
    mutate(
      .audit_diag_true = coalesce(final_diag_true_detection_herd, 0L) == 1L,
      .audit_slaughter_true = coalesce(detected_slaughter_herd, 0L) == 1L,
      .audit_total_positive_anim = coalesce(total_positive_anim, 0L),
      .audit_primary_sampled_animals = coalesce(primary_sampled_animals, 0L),
      .audit_final_diag_TP_herd = coalesce(final_diag_TP_herd, 0L),
      .audit_slaughter_TP_anim = coalesce(slaughter_TP_anim, 0L),
      .audit_slaughter_FP_anim = coalesce(slaughter_FP_anim, 0L),
      .audit_individual_samples_collected = .audit_primary_sampled_animals +
        if_else(coalesce(bulk_milk_selected, FALSE), coalesce(retest_sample_size, 0L), 0L),
      .audit_whole_herd_cattle = if_else(
        .audit_diag_true | .audit_slaughter_true,
        coalesce(herdsize, 0L),
        0L
      ),
      .audit_already_slaughtered_excluded = if_else(
        .audit_slaughter_true,
        pmin(coalesce(herdsize, 0L), coalesce(slaughter_total_used, 0L)),
        0L
      ),
      .audit_reactor_only = if_else(
        !.audit_diag_true & !.audit_slaughter_true & coalesce(final_diag_pos_anim, 0L) > 0L,
        coalesce(final_diag_pos_anim, 0L),
        0L
      )
    )

  out <- data %>%
    group_by(rep_id) %>%
    summarise(
      period = period_value,
      stage = stage_value,
      diagnostic_pathway = params$diagnostic_pathway %||% "individual",
      bulk_milk_enabled = isTRUE(params$enable_bulk_milk),
      bulk_milk_program_mode = if (isTRUE(params$enable_bulk_milk)) resolve_bulk_milk_program_mode(params) else "not_used",
      test_strategy = if (identical(params$diagnostic_pathway %||% "individual", "individual")) params$test_strategy %||% "series" else "series",
      nb_herds = n(),
      nb_positive_herds = sum(herd_positive, na.rm = TRUE),
      nb_infected_herds_all = sum(herd_positive == 1L, na.rm = TRUE),
      total_positive_anim = sum(total_positive_anim, na.rm = TRUE),
      total_population_animals = sum(herdsize, na.rm = TRUE),
      population_age_lt1 = sum(coalesce(population_lt1, 0L), na.rm = TRUE),
      population_age_1_2 = sum(coalesce(population_age1_2, 0L), na.rm = TRUE),
      population_age_2_5 = sum(coalesce(population_age2_5, 0L), na.rm = TRUE),
      population_age_5plus = sum(coalesce(population_age5plus, 0L), na.rm = TRUE),
      infected_age_lt1_total = sum(coalesce(infected_age_lt1, 0L), na.rm = TRUE),
      infected_age_1_2_total = sum(coalesce(infected_age_age1_2, 0L), na.rm = TRUE),
      infected_age_2_5_total = sum(coalesce(infected_age_age2_5, 0L), na.rm = TRUE),
      infected_age_5plus_total = sum(coalesce(infected_age_age5plus, 0L), na.rm = TRUE),
      mean_age_months_population = if (sum(herdsize, na.rm = TRUE) > 0L) weighted.mean(mean_age_months, herdsize, na.rm = TRUE) else NA_real_,
      selected_group = selected_group_value,
      nb_herds_selected_rotation = if (is_end_stage && classic_enabled) sum(coalesce(selected_by_rotation, FALSE), na.rm = TRUE) else 0L,
      nb_herds_selected = if (is_end_stage) sum(coalesce(selected_for_test, FALSE), na.rm = TRUE) else 0L,
      nb_herds_tested = if (is_end_stage) sum(coalesce(diagnostic_tested_herd, FALSE), na.rm = TRUE) else 0L,
      nb_serology_herds_selected = if (is_end_stage) sum(coalesce(selected_for_serology, FALSE), na.rm = TRUE) else 0L,
      nb_serology_herds_tested = if (is_end_stage) sum(coalesce(selected_for_serology, FALSE) & coalesce(sample_size, 0L) > 0L, na.rm = TRUE) else 0L,
      nb_dairy_herds = sum(coalesce(is_dairy_herd, FALSE), na.rm = TRUE),
      nb_classic_eligible_herds = if (is_end_stage && classic_enabled) {
        if (isTRUE(params$enable_bulk_milk) && identical(resolve_bulk_milk_program_mode(params), "combined")) {
          sum(!coalesce(is_dairy_herd, FALSE), na.rm = TRUE)
        } else {
          n()
        }
      } else 0L,
      nb_risk_eligible_herds = if (is_end_stage) {
        program_mask <- if (isTRUE(params$enable_bulk_milk) &&
                            identical(resolve_bulk_milk_program_mode(params), "bulk_only")) {
          coalesce(is_dairy_herd, FALSE)
        } else {
          rep(TRUE, n())
        }
        sum(program_mask & coalesce(risk_eligible_herd, FALSE), na.rm = TRUE)
      } else 0L,
      nb_dairy_herds_selected = if (is_end_stage) sum(coalesce(bulk_milk_selected, FALSE), na.rm = TRUE) else 0L,
      nb_bulk_milk_herds_selected = nb_dairy_herds_selected,
      # Dénominateur des sensibilités troupeau : troupeaux réellement infectés
      # effectivement soumis à au moins un programme diagnostique de l'year.
      nb_infected_herds_tested = if (is_end_stage)
        sum(herd_positive == 1L & coalesce(diagnostic_tested_herd, FALSE), na.rm = TRUE) else 0L,
      nb_bovins_age_eligible_test1 = if (is_end_stage) sum(if_else(coalesce(selected_for_serology, FALSE), coalesce(nb_test_age_eligible, 0L), 0L), na.rm = TRUE) else 0L,
      renewed_young_anim = if (is_end_stage) sum(coalesce(renewed_young_anim, 0L), na.rm = TRUE) else 0L,
      movement_source_refill_anim = if (is_end_stage) sum(coalesce(movement_source_refill_anim, 0L), na.rm = TRUE) else 0L,
      infected_destination_swap_anim = if (is_end_stage) sum(coalesce(infected_destination_swap_anim, 0L), na.rm = TRUE) else 0L,
      nb_new_positive_herds_import = sum(coalesce(new_positive_herd_import, 0L), na.rm = TRUE),
      transported_infected_anim = sum(coalesce(transported_infected_anim, 0), na.rm = TRUE),

      slaughter_requested_anim = if (is_end_stage) sum(coalesce(slaughter_total_input_raw, 0), na.rm = TRUE) else 0,
      slaughter_capped_anim = if (is_end_stage) sum(pmax(0, coalesce(slaughter_total_input_raw, 0) - coalesce(slaughter_total_used, 0)), na.rm = TRUE) else 0,
      nb_bovins_abattoir = if (is_end_stage) sum(coalesce(slaughter_total_used, 0), na.rm = TRUE) else 0,
      infected_slaughter_anim = if (is_end_stage) sum(coalesce(infected_slaughter, 0), na.rm = TRUE) else 0,
      noninfected_slaughter_anim = if (is_end_stage) sum(coalesce(noninfected_slaughter, 0), na.rm = TRUE) else 0,
      slaughter_TP_anim = if (is_end_stage) sum(coalesce(slaughter_TP_anim, 0), na.rm = TRUE) else 0,
      slaughter_FN_anim = if (is_end_stage) sum(coalesce(slaughter_FN_anim, 0), na.rm = TRUE) else 0,
      slaughter_FP_anim = if (is_end_stage) sum(coalesce(slaughter_FP_anim, 0), na.rm = TRUE) else 0,
      slaughter_TN_anim = if (is_end_stage) sum(coalesce(slaughter_TN_anim, 0), na.rm = TRUE) else 0,
      slaughter_pos_anim = if (is_end_stage) sum(coalesce(slaughter_pos_anim, 0), na.rm = TRUE) else 0,
      slaughter_pos_herd = if (is_end_stage) sum(coalesce(slaughter_pos_herd, 0), na.rm = TRUE) else 0,
      detected_slaughter_anim = if (is_end_stage) sum(coalesce(detected_slaughter_anim, 0), na.rm = TRUE) else 0,
      detected_slaughter_herd = if (is_end_stage) sum(coalesce(detected_slaughter_herd, 0), na.rm = TRUE) else 0,
      slaughter_TP_herd = if (is_end_stage) sum(coalesce(slaughter_TP_herd, 0), na.rm = TRUE) else 0,
      slaughter_FP_herd = if (is_end_stage) sum(coalesce(slaughter_FP_herd, 0), na.rm = TRUE) else 0,
      infected_herds_with_slaughter = if (is_end_stage) sum(herd_positive == 1 & coalesce(slaughter_total_used, 0L) > 0L, na.rm = TRUE) else 0L,
      infected_anim_in_herds_with_slaughter = if (is_end_stage) sum(
        if_else(
          herd_positive == 1 & coalesce(slaughter_total_used, 0L) > 0L,
          .audit_total_positive_anim,
          0L
        ),
        na.rm = TRUE
      ) else 0L,
      slaughter_fraction_infected_herds_detected = if (is_end_stage) {
        den <- sum(herd_positive == 1 & coalesce(slaughter_total_used, 0L) > 0L, na.rm = TRUE)
        if (den > 0) sum(as.integer(.audit_slaughter_true), na.rm = TRUE) / den else NA_real_
      } else NA_real_,
      slaughter_fraction_infected_anim_arriving = if (is_end_stage) {
        den <- sum(
          if_else(
            herd_positive == 1 & coalesce(slaughter_total_used, 0L) > 0L,
            .audit_total_positive_anim,
            0L
          ),
          na.rm = TRUE
        )
        if (den > 0) sum(coalesce(infected_slaughter, 0L), na.rm = TRUE) / den else NA_real_
      } else NA_real_,
      slaughter_true_detection_rate = if (is_end_stage) {
        den <- sum(coalesce(infected_slaughter, 0), na.rm = TRUE)
        if (den > 0) sum(.audit_slaughter_TP_anim, na.rm = TRUE) / den else NA_real_
      } else NA_real_,
      slaughter_false_positive_rate = if (is_end_stage) {
        den <- sum(coalesce(noninfected_slaughter, 0), na.rm = TRUE)
        if (den > 0) sum(.audit_slaughter_FP_anim, na.rm = TRUE) / den else NA_real_
      } else NA_real_,
      slaughter_observed_specificity = if (is_end_stage) {
        den <- sum(coalesce(noninfected_slaughter, 0), na.rm = TRUE)
        if (den > 0) 1 - sum(.audit_slaughter_FP_anim, na.rm = TRUE) / den else NA_real_
      } else NA_real_,

      primary_sampled_animals = if (is_end_stage) sum(coalesce(primary_sampled_animals, 0L), na.rm = TRUE) else 0L,
      # Costs opérationnels de prélèvement : une visite vétérinaire est comptée
      # pour un troupeau avec prélèvement sérologique primaire, ou pour le suivi
      # individuel déclenché après un lait de tank positif. Le Test 2 classique
      # réutilise l'échantillon individuel déjà prélevé et ne crée donc pas une
      # seconde visite ni une seconde prise d'échantillon.
      nb_vet_sampling_visits = if (is_end_stage) sum(
        (coalesce(selected_for_serology, FALSE) & coalesce(sample_size, 0L) > 0L) |
          (coalesce(bulk_milk_selected, FALSE) & coalesce(retest_sample_size, 0L) > 0L),
        na.rm = TRUE
      ) else 0L,
      nb_individual_samples_collected = if (is_end_stage)
        sum(.audit_individual_samples_collected, na.rm = TRUE) else 0L,
      primary_test_units = if (is_end_stage) sum(coalesce(primary_test_units, 0L), na.rm = TRUE) else 0L,
      primary_positive_units = if (is_end_stage) sum(coalesce(primary_positive_units, 0L), na.rm = TRUE) else 0L,
      primary_TP_units = if (is_end_stage) sum(coalesce(primary_TP_units, 0L), na.rm = TRUE) else 0L,
      primary_FP_units = if (is_end_stage) sum(coalesce(primary_FP_units, 0L), na.rm = TRUE) else 0L,
      serology_primary_test_units = if (is_end_stage) sum(coalesce(serology_primary_test_units, 0L), na.rm = TRUE) else 0L,
      serology_primary_positive_units = if (is_end_stage) sum(coalesce(serology_primary_positive_units, 0L), na.rm = TRUE) else 0L,
      serology_primary_TP_units = if (is_end_stage) sum(coalesce(serology_primary_TP_units, 0L), na.rm = TRUE) else 0L,
      serology_primary_FP_units = if (is_end_stage) sum(coalesce(serology_primary_FP_units, 0L), na.rm = TRUE) else 0L,
      pool_n = if (is_end_stage) sum(coalesce(pool_n, 0L), na.rm = TRUE) else 0L,
      pool_positive_n = if (is_end_stage) sum(coalesce(pool_positive_n, 0L), na.rm = TRUE) else 0L,
      animals_in_positive_pools = if (is_end_stage) sum(coalesce(animals_in_positive_pools, 0L), na.rm = TRUE) else 0L,
      bulk_milk_tested = if (is_end_stage) sum(coalesce(bulk_milk_tested, 0L), na.rm = TRUE) else 0L,
      bulk_milk_positive = if (is_end_stage) sum(coalesce(bulk_milk_positive, 0L), na.rm = TRUE) else 0L,

      # Compatibilité des sorties historiques : nb_bovins_test1 représente les
      # bovins prélevés à l'étape primaire. Il vaut 0 pour le lait de tank.
      nb_bovins_test1 = if (is_end_stage) sum(.audit_primary_sampled_animals, na.rm = TRUE) else 0L,
      test1_pos_anim = if (is_end_stage) sum(coalesce(total_test_pos_anim, 0), na.rm = TRUE) else 0,
      test1_TP_anim = if (is_end_stage) sum(coalesce(test_TP_anim, 0), na.rm = TRUE) else 0,
      test1_FP_anim = if (is_end_stage) sum(coalesce(test_FP_anim, 0), na.rm = TRUE) else 0,

      nb_bovins_test2 = if (is_end_stage) sum(coalesce(retest_sample_size, 0), na.rm = TRUE) else 0,
      test2_pos_anim = if (is_end_stage) sum(coalesce(total_retest_pos_anim, 0), na.rm = TRUE) else 0,
      test2_TP_anim = if (is_end_stage) sum(coalesce(retest_TP_TP_anim, 0), na.rm = TRUE) else 0,
      test2_FP_anim = if (is_end_stage) sum(coalesce(retest_FP_FP_anim, 0), na.rm = TRUE) else 0,

      test1_pos_herd = if (is_end_stage) sum(if_else(coalesce(selected_for_serology, FALSE), coalesce(test_pos_herd, 0L), 0L), na.rm = TRUE) else 0L,
      test1_TP_herd = if (is_end_stage) sum(if_else(coalesce(selected_for_serology, FALSE), coalesce(test_TP_herd, 0L), 0L), na.rm = TRUE) else 0L,
      test1_FP_herd = if (is_end_stage) sum(if_else(coalesce(selected_for_serology, FALSE), coalesce(test_FP_herd, 0L), 0L), na.rm = TRUE) else 0L,
      nb_herds_test2 = if (is_end_stage) sum(coalesce(retest_sample_size, 0L) > 0L, na.rm = TRUE) else 0L,
      test2_pos_herd = if (is_end_stage) sum(coalesce(retest_trp_pos, 0), na.rm = TRUE) else 0,
      test2_TP_herd = if (is_end_stage) sum(coalesce(test2_TP_herd, 0), na.rm = TRUE) else 0,
      test2_FP_herd = if (is_end_stage) sum(coalesce(test2_FP_herd, 0), na.rm = TRUE) else 0,

      final_diag_pos_anim = if (is_end_stage) sum(coalesce(final_diag_pos_anim, 0L), na.rm = TRUE) else 0L,
      final_diag_TP_anim = if (is_end_stage) sum(coalesce(final_diag_TP_anim, 0L), na.rm = TRUE) else 0L,
      final_diag_FP_anim = if (is_end_stage) sum(coalesce(final_diag_FP_anim, 0L), na.rm = TRUE) else 0L,
      final_diag_pos_herd = if (is_end_stage) sum(coalesce(final_diag_pos_herd, 0L), na.rm = TRUE) else 0L,
      final_diag_TP_herd = if (is_end_stage) sum(coalesce(final_diag_TP_herd, 0L), na.rm = TRUE) else 0L,
      final_diag_FP_herd = if (is_end_stage) sum(coalesce(final_diag_FP_herd, 0L), na.rm = TRUE) else 0L,
      final_diag_true_detection_herd = if (is_end_stage) sum(coalesce(final_diag_true_detection_herd, 0L), na.rm = TRUE) else 0L,

      # Economic culling audit. Slaughterhouse surveillance represents cattle that
      # have already been routinely slaughtered. They have no direct surveillance
      # cost. The routine-slaughter exclusion is applied ONLY when the herd has a
      # true slaughterhouse detection (>=1 slaughter_TP_anim). A diagnostic-only
      # confirmation does not receive this slaughterhouse exclusion. If both pathways
      # confirm the same herd, the exclusion applies because a true slaughterhouse
      # detection occurred. This affects costs only; the epidemiological state keeps
      # the full-herd depopulation rule.
      cull_herds_diag_only = if (is_end_stage) sum(.audit_diag_true & !.audit_slaughter_true, na.rm = TRUE) else 0L,
      cull_herds_slaughter_only = if (is_end_stage) sum(!.audit_diag_true & .audit_slaughter_true, na.rm = TRUE) else 0L,
      cull_herds_both = if (is_end_stage) sum(.audit_diag_true & .audit_slaughter_true, na.rm = TRUE) else 0L,
      cull_cattle_whole_herd_before_slaughter_exclusion = if (is_end_stage)
        sum(.audit_whole_herd_cattle, na.rm = TRUE) else 0L,
      cull_cattle_already_slaughtered_excluded = if (is_end_stage)
        sum(.audit_already_slaughtered_excluded, na.rm = TRUE) else 0L,
      cull_cattle_reactor_only = if (is_end_stage)
        sum(.audit_reactor_only, na.rm = TRUE) else 0L,
      cull_cattle_diag_only = if (is_end_stage)
        sum(if_else(.audit_diag_true & !.audit_slaughter_true, coalesce(herdsize, 0L), 0L), na.rm = TRUE) else 0L,
      cull_cattle_slaughter_triggered_before_exclusion = if (is_end_stage)
        sum(if_else(.audit_slaughter_true, coalesce(herdsize, 0L), 0L), na.rm = TRUE) else 0L,
      cull_cattle_slaughter_triggered_excluded_already_slaughtered = if (is_end_stage)
        sum(if_else(.audit_slaughter_true, coalesce(slaughter_total_used, 0L), 0L), na.rm = TRUE) else 0L,
      cull_cattle_slaughter_triggered_payable = if (is_end_stage) {
        slaughter_before <- sum(if_else(.audit_slaughter_true, coalesce(herdsize, 0L), 0L), na.rm = TRUE)
        slaughter_already <- sum(if_else(.audit_slaughter_true, coalesce(slaughter_total_used, 0L), 0L), na.rm = TRUE)
        as.numeric(max(0, slaughter_before - slaughter_already))
      } else 0,
      cull_cattle_farm_payable = if (is_end_stage)
        sum(if_else(.audit_diag_true & !.audit_slaughter_true, coalesce(herdsize, 0L), 0L), na.rm = TRUE) else 0L,
      cull_cattle_payable = if (is_end_stage) {
        whole_before <- sum(.audit_whole_herd_cattle, na.rm = TRUE)
        already_slaughtered <- sum(.audit_already_slaughtered_excluded, na.rm = TRUE)
        reactor_only <- sum(.audit_reactor_only, na.rm = TRUE)
        as.numeric(max(0, whole_before - already_slaughtered + reactor_only))
      } else 0,
      # Sensitivity troupeau attendue (HSe) : moyenne, parmi les troupeaux
      # réellement infectés effectivement soumis à un programme diagnostique, de la
      # probabilité conditionnelle de détecter >= 1 bovin réellement infecté.
      expected_detected_infected_herds = if (is_end_stage)
        sum(coalesce(expected_hse_herd, 0), na.rm = TRUE) else 0,
      herd_sensitivity_expected = if (is_end_stage) {
        idx <- herd_positive == 1L & coalesce(diagnostic_tested_herd, FALSE)
        if (any(idx)) mean(expected_hse_herd[idx], na.rm = TRUE) else NA_real_
      } else NA_real_,
      # Sorties Monte-Carlo réalisées. La première décrit la proportion de
      # troupeaux infectés ayant un résultat de stratégie positif avant confirmation
      # (elle peut inclure une positivité due uniquement à un FP animal).
      herd_positive_rate_strategy_realized = if (is_end_stage) {
        den <- sum(herd_positive == 1L & coalesce(diagnostic_tested_herd, FALSE), na.rm = TRUE)
        if (den > 0L) sum(.audit_final_diag_TP_herd, na.rm = TRUE) / den else NA_real_
      } else NA_real_,
      # HSe réalisée : proportion des troupeaux infectés effectivement testés
      # dans lesquels >= 1 bovin réellement infecté a effectivement été détecté.
      herd_sensitivity_realized = if (is_end_stage) {
        den <- sum(herd_positive == 1L & coalesce(diagnostic_tested_herd, FALSE), na.rm = TRUE)
        if (den > 0L) sum(as.integer(.audit_diag_true), na.rm = TRUE) / den else NA_real_
      } else NA_real_,

      hse_serology_conditional_expected = if (is_end_stage) {
        idx <- herd_positive == 1L & coalesce(selected_for_serology, FALSE) & sample_size > 0L
        if (any(idx)) mean(expected_hse_herd[idx], na.rm = TRUE) else NA_real_
      } else NA_real_,
      hse_tank_conditional_expected = if (is_end_stage) {
        idx <- herd_positive == 1L & coalesce(bulk_milk_selected, FALSE)
        if (any(idx)) mean(expected_hse_herd[idx], na.rm = TRUE) else NA_real_
      } else NA_real_,
      hse_serology_conditional_realized = if (is_end_stage) {
        eligible <- herd_positive == 1L & coalesce(selected_for_serology, FALSE) & sample_size > 0L
        den <- sum(eligible, na.rm = TRUE)
        if (den > 0L) sum(as.integer(.audit_diag_true & eligible), na.rm = TRUE) / den else NA_real_
      } else NA_real_,
      hse_tank_conditional_realized = if (is_end_stage) {
        eligible <- herd_positive == 1L & coalesce(bulk_milk_selected, FALSE)
        den <- sum(eligible, na.rm = TRUE)
        if (den > 0L) sum(as.integer(.audit_diag_true & eligible), na.rm = TRUE) / den else NA_real_
      } else NA_real_,
      hse_scenario_program_expected = if (is_end_stage) {
        idx <- herd_positive == 1L
        if (any(idx)) mean(coalesce(expected_hse_scenario_program[idx], 0), na.rm = TRUE) else NA_real_
      } else NA_real_,
      hse_scenario_program_realized = if (is_end_stage) {
        den <- sum(herd_positive == 1L, na.rm = TRUE)
        if (den > 0L) sum(as.integer(.audit_diag_true), na.rm = TRUE) / den else NA_real_
      } else NA_real_,
      hse_slaughter_conditional_expected = if (is_end_stage) {
        idx <- herd_positive == 1L & coalesce(slaughter_total_used, 0L) > 0L
        if (any(idx)) mean(expected_hse_slaughter[idx], na.rm = TRUE) else NA_real_
      } else NA_real_,
      hse_slaughter_conditional_realized = if (is_end_stage) {
        den <- sum(herd_positive == 1L & coalesce(slaughter_total_used, 0L) > 0L, na.rm = TRUE)
        if (den > 0L) sum(as.integer(.audit_slaughter_true), na.rm = TRUE) / den else NA_real_
      } else NA_real_,
      hse_slaughter_program_expected = if (is_end_stage) {
        idx <- herd_positive == 1L
        if (any(idx)) mean(if_else(coalesce(slaughter_total_used, 0L) > 0L, coalesce(expected_hse_slaughter, 0), 0)[idx], na.rm = TRUE) else NA_real_
      } else NA_real_,
      hse_slaughter_program_realized = if (is_end_stage) {
        den <- sum(herd_positive == 1L, na.rm = TRUE)
        if (den > 0L) sum(as.integer(.audit_slaughter_true), na.rm = TRUE) / den else NA_real_
      } else NA_real_,
      hse_whole_program_expected = if (is_end_stage) {
        idx <- herd_positive == 1L
        if (any(idx)) mean(coalesce(expected_hse_whole_program[idx], 0), na.rm = TRUE) else NA_real_
      } else NA_real_,
      hse_whole_program_realized = if (is_end_stage) {
        den <- sum(herd_positive == 1L, na.rm = TRUE)
        if (den > 0L) sum(coalesce(program_true_detection_herd, 0L), na.rm = TRUE) / den else NA_real_
      } else NA_real_,

      retest_TP_TP_herd = sum(coalesce(retest_trp_TP_TP, 0), na.rm = TRUE),
      nb_bovins_abattus = if (is_end_stage) sum(coalesce(total_kill_for_new_monitoring, 0), na.rm = TRUE) else 0,
      nb_bovins_abattus_facturables = if (is_end_stage) as.numeric(cull_cattle_payable) else 0,
      total_anim_kill_monitoring = nb_bovins_abattus,
      herd_doublepos = sum(coalesce(doublepos, 0), na.rm = TRUE),
      .groups = "drop"
    )

  # Une répétition entièrement assainie ne doit pas disparaître des statistiques.
  # On réintroduit donc explicitement toutes les répétitions attendues avec des
  # comptes à zéro, tout en laissant les taux sans dénominateur à NA.
  rate_cols <- c(
    "herd_sensitivity_expected",
    "herd_positive_rate_strategy_realized",
    "herd_sensitivity_realized",
    "hse_serology_conditional_expected", "hse_tank_conditional_expected",
    "hse_serology_conditional_realized", "hse_tank_conditional_realized",
    "hse_scenario_program_expected", "hse_scenario_program_realized",
    "hse_slaughter_conditional_expected", "hse_slaughter_conditional_realized",
    "hse_slaughter_program_expected", "hse_slaughter_program_realized",
    "hse_whole_program_expected", "hse_whole_program_realized",
    "slaughter_fraction_infected_herds_detected",
    "slaughter_fraction_infected_anim_arriving",
    "slaughter_true_detection_rate",
    "slaughter_false_positive_rate",
    "slaughter_observed_specificity"
  )
  meta_cols <- c("rep_id", "period", "stage", "selected_group", "diagnostic_pathway", "bulk_milk_enabled", "bulk_milk_program_mode", "test_strategy")

  out <- tibble(rep_id = seq_len(as.integer(params$n_rep))) %>%
    left_join(out, by = "rep_id") %>%
    mutate(
      period = period_value,
      stage = stage_value,
      selected_group = selected_group_value,
      diagnostic_pathway = params$diagnostic_pathway %||% "individual",
      bulk_milk_enabled = isTRUE(params$enable_bulk_milk),
      bulk_milk_program_mode = if (isTRUE(params$enable_bulk_milk)) resolve_bulk_milk_program_mode(params) else "not_used",
      test_strategy = if (identical(params$diagnostic_pathway %||% "individual", "individual")) params$test_strategy %||% "series" else "series"
    )

  zero_cols <- setdiff(names(out), c(meta_cols, rate_cols))
  out <- out %>%
    mutate(across(all_of(zero_cols), ~coalesce(.x, 0))) %>%
    mutate(
      proportion_herds_selected_rotation = if_else(nb_classic_eligible_herds > 0, nb_herds_selected_rotation / nb_classic_eligible_herds, 0),
      proportion_herds_selected = if_else(nb_herds > 0, nb_herds_selected / nb_herds, 0),
      proportion_herds_tested = if_else(nb_herds > 0, nb_herds_tested / nb_herds, 0)
    ) %>%
    relocate(period, stage, rep_id)

  out
}

# ---------------------------------------------------------------------
# Fast annual summary for the one-repetition execution path.
#
# The implementation below was validated separately against summary_table()
# over 1,346 exact-equivalence cases, including diagnostic/bulk-milk branches,
# edge cases, randomized stress cases and a 17,704-herd synthetic dataset.
# summary_table() above remains unchanged and is retained as the scientific
# reference implementation. The first real end-of-year summary of every run is
# compared exactly against that reference before the fast result is accepted.
# ---------------------------------------------------------------------
summary_table_one_rep_candidate <- function(data, period, stage, params) {
  # Conservative fast path only. All unsupported/ambiguous cases use the
  # validated 31.11.1 reference implementation.
  if (nrow(data) == 0L ||
      as.integer(params$n_rep %||% 1L) != 1L ||
      length(unique(data$rep_id)) != 1L) {
    return(summary_table(data, period, stage, params))
  }
  rep_id_value <- data$rep_id[[1L]]
  n_rows <- nrow(data)
  period_value <- as.integer(period)
  stage_value <- as.character(stage)
  is_end_stage <- identical(stage_value, "end")
  classic_enabled <- classic_testing_enabled(params)
  selected_group_value <- if (is_end_stage && classic_enabled) {
    ((period_value - 1L) %% as.integer(params$group_divisor)) + 1L
  } else {
    NA_integer_
  }

  # Row-level economic audit flags/quantities are computed BEFORE summarise().
  # This is intentional: dplyr::summarise() makes newly created summary names
  # available to later expressions. Reusing names such as
  # final_diag_true_detection_herd or detected_slaughter_herd later in the same
  # summarise() can therefore replace the original herd-level vectors by scalars.
  # These private helper columns preserve the herd-level values unambiguously.
  data <- data %>%
    mutate(
      .audit_diag_true = coalesce(final_diag_true_detection_herd, 0L) == 1L,
      .audit_slaughter_true = coalesce(detected_slaughter_herd, 0L) == 1L,
      .audit_total_positive_anim = coalesce(total_positive_anim, 0L),
      .audit_primary_sampled_animals = coalesce(primary_sampled_animals, 0L),
      .audit_final_diag_TP_herd = coalesce(final_diag_TP_herd, 0L),
      .audit_slaughter_TP_anim = coalesce(slaughter_TP_anim, 0L),
      .audit_slaughter_FP_anim = coalesce(slaughter_FP_anim, 0L),
      .audit_individual_samples_collected = .audit_primary_sampled_animals +
        if_else(coalesce(bulk_milk_selected, FALSE), coalesce(retest_sample_size, 0L), 0L),
      .audit_whole_herd_cattle = if_else(
        .audit_diag_true | .audit_slaughter_true,
        coalesce(herdsize, 0L),
        0L
      ),
      .audit_already_slaughtered_excluded = if_else(
        .audit_slaughter_true,
        pmin(coalesce(herdsize, 0L), coalesce(slaughter_total_used, 0L)),
        0L
      ),
      .audit_reactor_only = if_else(
        !.audit_diag_true & !.audit_slaughter_true & coalesce(final_diag_pos_anim, 0L) > 0L,
        coalesce(final_diag_pos_anim, 0L),
        0L
      )
    )

  summary_values <- with(data, {
    period <- period_value
    stage <- stage_value
    diagnostic_pathway <- params$diagnostic_pathway %||% "individual"
    bulk_milk_enabled <- isTRUE(params$enable_bulk_milk)
    bulk_milk_program_mode <- if (isTRUE(params$enable_bulk_milk)) resolve_bulk_milk_program_mode(params) else "not_used"
    test_strategy <- if (identical(params$diagnostic_pathway %||% "individual", "individual")) params$test_strategy %||% "series" else "series"
    nb_herds <- n_rows
    nb_positive_herds <- sum(herd_positive, na.rm = TRUE)
    nb_infected_herds_all <- sum(herd_positive == 1L, na.rm = TRUE)
    total_positive_anim <- sum(total_positive_anim, na.rm = TRUE)
    total_population_animals <- sum(herdsize, na.rm = TRUE)
    population_age_lt1 <- sum(coalesce(population_lt1, 0L), na.rm = TRUE)
    population_age_1_2 <- sum(coalesce(population_age1_2, 0L), na.rm = TRUE)
    population_age_2_5 <- sum(coalesce(population_age2_5, 0L), na.rm = TRUE)
    population_age_5plus <- sum(coalesce(population_age5plus, 0L), na.rm = TRUE)
    infected_age_lt1_total <- sum(coalesce(infected_age_lt1, 0L), na.rm = TRUE)
    infected_age_1_2_total <- sum(coalesce(infected_age_age1_2, 0L), na.rm = TRUE)
    infected_age_2_5_total <- sum(coalesce(infected_age_age2_5, 0L), na.rm = TRUE)
    infected_age_5plus_total <- sum(coalesce(infected_age_age5plus, 0L), na.rm = TRUE)
    mean_age_months_population <- if (sum(herdsize, na.rm = TRUE) > 0L) weighted.mean(mean_age_months, herdsize, na.rm = TRUE) else NA_real_
    selected_group <- selected_group_value
    nb_herds_selected_rotation <- if (is_end_stage && classic_enabled) sum(coalesce(selected_by_rotation, FALSE), na.rm = TRUE) else 0L
    nb_herds_selected <- if (is_end_stage) sum(coalesce(selected_for_test, FALSE), na.rm = TRUE) else 0L
    nb_herds_tested <- if (is_end_stage) sum(coalesce(diagnostic_tested_herd, FALSE), na.rm = TRUE) else 0L
    nb_serology_herds_selected <- if (is_end_stage) sum(coalesce(selected_for_serology, FALSE), na.rm = TRUE) else 0L
    nb_serology_herds_tested <- if (is_end_stage) sum(coalesce(selected_for_serology, FALSE) & coalesce(sample_size, 0L) > 0L, na.rm = TRUE) else 0L
    nb_dairy_herds <- sum(coalesce(is_dairy_herd, FALSE), na.rm = TRUE)
    nb_classic_eligible_herds <- if (is_end_stage && classic_enabled) {
            if (isTRUE(params$enable_bulk_milk) && identical(resolve_bulk_milk_program_mode(params), "combined")) {
              sum(!coalesce(is_dairy_herd, FALSE), na.rm = TRUE)
            } else {
              n_rows
            }
          } else 0L
    nb_risk_eligible_herds <- if (is_end_stage) {
            program_mask <- if (isTRUE(params$enable_bulk_milk) &&
                                identical(resolve_bulk_milk_program_mode(params), "bulk_only")) {
              coalesce(is_dairy_herd, FALSE)
            } else {
              rep(TRUE, n_rows)
            }
            sum(program_mask & coalesce(risk_eligible_herd, FALSE), na.rm = TRUE)
          } else 0L
    nb_dairy_herds_selected <- if (is_end_stage) sum(coalesce(bulk_milk_selected, FALSE), na.rm = TRUE) else 0L
    nb_bulk_milk_herds_selected <- nb_dairy_herds_selected
    nb_infected_herds_tested <- if (is_end_stage)
            sum(herd_positive == 1L & coalesce(diagnostic_tested_herd, FALSE), na.rm = TRUE) else 0L
    nb_bovins_age_eligible_test1 <- if (is_end_stage) sum(if_else(coalesce(selected_for_serology, FALSE), coalesce(nb_test_age_eligible, 0L), 0L), na.rm = TRUE) else 0L
    renewed_young_anim <- if (is_end_stage) sum(coalesce(renewed_young_anim, 0L), na.rm = TRUE) else 0L
    movement_source_refill_anim <- if (is_end_stage) sum(coalesce(movement_source_refill_anim, 0L), na.rm = TRUE) else 0L
    infected_destination_swap_anim <- if (is_end_stage) sum(coalesce(infected_destination_swap_anim, 0L), na.rm = TRUE) else 0L
    nb_new_positive_herds_import <- sum(coalesce(new_positive_herd_import, 0L), na.rm = TRUE)
    transported_infected_anim <- sum(coalesce(transported_infected_anim, 0), na.rm = TRUE)
    slaughter_requested_anim <- if (is_end_stage) sum(coalesce(slaughter_total_input_raw, 0), na.rm = TRUE) else 0
    slaughter_capped_anim <- if (is_end_stage) sum(pmax(0, coalesce(slaughter_total_input_raw, 0) - coalesce(slaughter_total_used, 0)), na.rm = TRUE) else 0
    nb_bovins_abattoir <- if (is_end_stage) sum(coalesce(slaughter_total_used, 0), na.rm = TRUE) else 0
    infected_slaughter_anim <- if (is_end_stage) sum(coalesce(infected_slaughter, 0), na.rm = TRUE) else 0
    noninfected_slaughter_anim <- if (is_end_stage) sum(coalesce(noninfected_slaughter, 0), na.rm = TRUE) else 0
    slaughter_TP_anim <- if (is_end_stage) sum(coalesce(slaughter_TP_anim, 0), na.rm = TRUE) else 0
    slaughter_FN_anim <- if (is_end_stage) sum(coalesce(slaughter_FN_anim, 0), na.rm = TRUE) else 0
    slaughter_FP_anim <- if (is_end_stage) sum(coalesce(slaughter_FP_anim, 0), na.rm = TRUE) else 0
    slaughter_TN_anim <- if (is_end_stage) sum(coalesce(slaughter_TN_anim, 0), na.rm = TRUE) else 0
    slaughter_pos_anim <- if (is_end_stage) sum(coalesce(slaughter_pos_anim, 0), na.rm = TRUE) else 0
    slaughter_pos_herd <- if (is_end_stage) sum(coalesce(slaughter_pos_herd, 0), na.rm = TRUE) else 0
    detected_slaughter_anim <- if (is_end_stage) sum(coalesce(detected_slaughter_anim, 0), na.rm = TRUE) else 0
    detected_slaughter_herd <- if (is_end_stage) sum(coalesce(detected_slaughter_herd, 0), na.rm = TRUE) else 0
    slaughter_TP_herd <- if (is_end_stage) sum(coalesce(slaughter_TP_herd, 0), na.rm = TRUE) else 0
    slaughter_FP_herd <- if (is_end_stage) sum(coalesce(slaughter_FP_herd, 0), na.rm = TRUE) else 0
    infected_herds_with_slaughter <- if (is_end_stage) sum(herd_positive == 1 & coalesce(slaughter_total_used, 0L) > 0L, na.rm = TRUE) else 0L
    infected_anim_in_herds_with_slaughter <- if (is_end_stage) sum(
            if_else(
              herd_positive == 1 & coalesce(slaughter_total_used, 0L) > 0L,
              .audit_total_positive_anim,
              0L
            ),
            na.rm = TRUE
          ) else 0L
    slaughter_fraction_infected_herds_detected <- if (is_end_stage) {
            den <- sum(herd_positive == 1 & coalesce(slaughter_total_used, 0L) > 0L, na.rm = TRUE)
            if (den > 0) sum(as.integer(.audit_slaughter_true), na.rm = TRUE) / den else NA_real_
          } else NA_real_
    slaughter_fraction_infected_anim_arriving <- if (is_end_stage) {
            den <- sum(
              if_else(
                herd_positive == 1 & coalesce(slaughter_total_used, 0L) > 0L,
                .audit_total_positive_anim,
                0L
              ),
              na.rm = TRUE
            )
            if (den > 0) sum(coalesce(infected_slaughter, 0L), na.rm = TRUE) / den else NA_real_
          } else NA_real_
    slaughter_true_detection_rate <- if (is_end_stage) {
            den <- sum(coalesce(infected_slaughter, 0), na.rm = TRUE)
            if (den > 0) sum(.audit_slaughter_TP_anim, na.rm = TRUE) / den else NA_real_
          } else NA_real_
    slaughter_false_positive_rate <- if (is_end_stage) {
            den <- sum(coalesce(noninfected_slaughter, 0), na.rm = TRUE)
            if (den > 0) sum(.audit_slaughter_FP_anim, na.rm = TRUE) / den else NA_real_
          } else NA_real_
    slaughter_observed_specificity <- if (is_end_stage) {
            den <- sum(coalesce(noninfected_slaughter, 0), na.rm = TRUE)
            if (den > 0) 1 - sum(.audit_slaughter_FP_anim, na.rm = TRUE) / den else NA_real_
          } else NA_real_
    primary_sampled_animals <- if (is_end_stage) sum(coalesce(primary_sampled_animals, 0L), na.rm = TRUE) else 0L
    nb_vet_sampling_visits <- if (is_end_stage) sum(
            (coalesce(selected_for_serology, FALSE) & coalesce(sample_size, 0L) > 0L) |
              (coalesce(bulk_milk_selected, FALSE) & coalesce(retest_sample_size, 0L) > 0L),
            na.rm = TRUE
          ) else 0L
    nb_individual_samples_collected <- if (is_end_stage)
            sum(.audit_individual_samples_collected, na.rm = TRUE) else 0L
    primary_test_units <- if (is_end_stage) sum(coalesce(primary_test_units, 0L), na.rm = TRUE) else 0L
    primary_positive_units <- if (is_end_stage) sum(coalesce(primary_positive_units, 0L), na.rm = TRUE) else 0L
    primary_TP_units <- if (is_end_stage) sum(coalesce(primary_TP_units, 0L), na.rm = TRUE) else 0L
    primary_FP_units <- if (is_end_stage) sum(coalesce(primary_FP_units, 0L), na.rm = TRUE) else 0L
    serology_primary_test_units <- if (is_end_stage) sum(coalesce(serology_primary_test_units, 0L), na.rm = TRUE) else 0L
    serology_primary_positive_units <- if (is_end_stage) sum(coalesce(serology_primary_positive_units, 0L), na.rm = TRUE) else 0L
    serology_primary_TP_units <- if (is_end_stage) sum(coalesce(serology_primary_TP_units, 0L), na.rm = TRUE) else 0L
    serology_primary_FP_units <- if (is_end_stage) sum(coalesce(serology_primary_FP_units, 0L), na.rm = TRUE) else 0L
    pool_n <- if (is_end_stage) sum(coalesce(pool_n, 0L), na.rm = TRUE) else 0L
    pool_positive_n <- if (is_end_stage) sum(coalesce(pool_positive_n, 0L), na.rm = TRUE) else 0L
    animals_in_positive_pools <- if (is_end_stage) sum(coalesce(animals_in_positive_pools, 0L), na.rm = TRUE) else 0L
    bulk_milk_tested <- if (is_end_stage) sum(coalesce(bulk_milk_tested, 0L), na.rm = TRUE) else 0L
    bulk_milk_positive <- if (is_end_stage) sum(coalesce(bulk_milk_positive, 0L), na.rm = TRUE) else 0L
    nb_bovins_test1 <- if (is_end_stage) sum(.audit_primary_sampled_animals, na.rm = TRUE) else 0L
    test1_pos_anim <- if (is_end_stage) sum(coalesce(total_test_pos_anim, 0), na.rm = TRUE) else 0
    test1_TP_anim <- if (is_end_stage) sum(coalesce(test_TP_anim, 0), na.rm = TRUE) else 0
    test1_FP_anim <- if (is_end_stage) sum(coalesce(test_FP_anim, 0), na.rm = TRUE) else 0
    nb_bovins_test2 <- if (is_end_stage) sum(coalesce(retest_sample_size, 0), na.rm = TRUE) else 0
    test2_pos_anim <- if (is_end_stage) sum(coalesce(total_retest_pos_anim, 0), na.rm = TRUE) else 0
    test2_TP_anim <- if (is_end_stage) sum(coalesce(retest_TP_TP_anim, 0), na.rm = TRUE) else 0
    test2_FP_anim <- if (is_end_stage) sum(coalesce(retest_FP_FP_anim, 0), na.rm = TRUE) else 0
    test1_pos_herd <- if (is_end_stage) sum(if_else(coalesce(selected_for_serology, FALSE), coalesce(test_pos_herd, 0L), 0L), na.rm = TRUE) else 0L
    test1_TP_herd <- if (is_end_stage) sum(if_else(coalesce(selected_for_serology, FALSE), coalesce(test_TP_herd, 0L), 0L), na.rm = TRUE) else 0L
    test1_FP_herd <- if (is_end_stage) sum(if_else(coalesce(selected_for_serology, FALSE), coalesce(test_FP_herd, 0L), 0L), na.rm = TRUE) else 0L
    nb_herds_test2 <- if (is_end_stage) sum(coalesce(retest_sample_size, 0L) > 0L, na.rm = TRUE) else 0L
    test2_pos_herd <- if (is_end_stage) sum(coalesce(retest_trp_pos, 0), na.rm = TRUE) else 0
    test2_TP_herd <- if (is_end_stage) sum(coalesce(test2_TP_herd, 0), na.rm = TRUE) else 0
    test2_FP_herd <- if (is_end_stage) sum(coalesce(test2_FP_herd, 0), na.rm = TRUE) else 0
    final_diag_pos_anim <- if (is_end_stage) sum(coalesce(final_diag_pos_anim, 0L), na.rm = TRUE) else 0L
    final_diag_TP_anim <- if (is_end_stage) sum(coalesce(final_diag_TP_anim, 0L), na.rm = TRUE) else 0L
    final_diag_FP_anim <- if (is_end_stage) sum(coalesce(final_diag_FP_anim, 0L), na.rm = TRUE) else 0L
    final_diag_pos_herd <- if (is_end_stage) sum(coalesce(final_diag_pos_herd, 0L), na.rm = TRUE) else 0L
    final_diag_TP_herd <- if (is_end_stage) sum(coalesce(final_diag_TP_herd, 0L), na.rm = TRUE) else 0L
    final_diag_FP_herd <- if (is_end_stage) sum(coalesce(final_diag_FP_herd, 0L), na.rm = TRUE) else 0L
    final_diag_true_detection_herd <- if (is_end_stage) sum(coalesce(final_diag_true_detection_herd, 0L), na.rm = TRUE) else 0L
    cull_herds_diag_only <- if (is_end_stage) sum(.audit_diag_true & !.audit_slaughter_true, na.rm = TRUE) else 0L
    cull_herds_slaughter_only <- if (is_end_stage) sum(!.audit_diag_true & .audit_slaughter_true, na.rm = TRUE) else 0L
    cull_herds_both <- if (is_end_stage) sum(.audit_diag_true & .audit_slaughter_true, na.rm = TRUE) else 0L
    cull_cattle_whole_herd_before_slaughter_exclusion <- if (is_end_stage)
            sum(.audit_whole_herd_cattle, na.rm = TRUE) else 0L
    cull_cattle_already_slaughtered_excluded <- if (is_end_stage)
            sum(.audit_already_slaughtered_excluded, na.rm = TRUE) else 0L
    cull_cattle_reactor_only <- if (is_end_stage)
            sum(.audit_reactor_only, na.rm = TRUE) else 0L
    cull_cattle_diag_only <- if (is_end_stage)
            sum(if_else(.audit_diag_true & !.audit_slaughter_true, coalesce(herdsize, 0L), 0L), na.rm = TRUE) else 0L
    cull_cattle_slaughter_triggered_before_exclusion <- if (is_end_stage)
            sum(if_else(.audit_slaughter_true, coalesce(herdsize, 0L), 0L), na.rm = TRUE) else 0L
    cull_cattle_slaughter_triggered_excluded_already_slaughtered <- if (is_end_stage)
            sum(if_else(.audit_slaughter_true, coalesce(slaughter_total_used, 0L), 0L), na.rm = TRUE) else 0L
    cull_cattle_slaughter_triggered_payable <- if (is_end_stage) {
            slaughter_before <- sum(if_else(.audit_slaughter_true, coalesce(herdsize, 0L), 0L), na.rm = TRUE)
            slaughter_already <- sum(if_else(.audit_slaughter_true, coalesce(slaughter_total_used, 0L), 0L), na.rm = TRUE)
            as.numeric(max(0, slaughter_before - slaughter_already))
          } else 0
    cull_cattle_farm_payable <- if (is_end_stage)
            sum(if_else(.audit_diag_true & !.audit_slaughter_true, coalesce(herdsize, 0L), 0L), na.rm = TRUE) else 0L
    cull_cattle_payable <- if (is_end_stage) {
            whole_before <- sum(.audit_whole_herd_cattle, na.rm = TRUE)
            already_slaughtered <- sum(.audit_already_slaughtered_excluded, na.rm = TRUE)
            reactor_only <- sum(.audit_reactor_only, na.rm = TRUE)
            as.numeric(max(0, whole_before - already_slaughtered + reactor_only))
          } else 0
    expected_detected_infected_herds <- if (is_end_stage)
            sum(coalesce(expected_hse_herd, 0), na.rm = TRUE) else 0
    herd_sensitivity_expected <- if (is_end_stage) {
            idx <- herd_positive == 1L & coalesce(diagnostic_tested_herd, FALSE)
            if (any(idx)) mean(expected_hse_herd[idx], na.rm = TRUE) else NA_real_
          } else NA_real_
    herd_positive_rate_strategy_realized <- if (is_end_stage) {
            den <- sum(herd_positive == 1L & coalesce(diagnostic_tested_herd, FALSE), na.rm = TRUE)
            if (den > 0L) sum(.audit_final_diag_TP_herd, na.rm = TRUE) / den else NA_real_
          } else NA_real_
    herd_sensitivity_realized <- if (is_end_stage) {
            den <- sum(herd_positive == 1L & coalesce(diagnostic_tested_herd, FALSE), na.rm = TRUE)
            if (den > 0L) sum(as.integer(.audit_diag_true), na.rm = TRUE) / den else NA_real_
          } else NA_real_
    hse_serology_conditional_expected <- if (is_end_stage) {
            idx <- herd_positive == 1L & coalesce(selected_for_serology, FALSE) & sample_size > 0L
            if (any(idx)) mean(expected_hse_herd[idx], na.rm = TRUE) else NA_real_
          } else NA_real_
    hse_tank_conditional_expected <- if (is_end_stage) {
            idx <- herd_positive == 1L & coalesce(bulk_milk_selected, FALSE)
            if (any(idx)) mean(expected_hse_herd[idx], na.rm = TRUE) else NA_real_
          } else NA_real_
    hse_serology_conditional_realized <- if (is_end_stage) {
            eligible <- herd_positive == 1L & coalesce(selected_for_serology, FALSE) & sample_size > 0L
            den <- sum(eligible, na.rm = TRUE)
            if (den > 0L) sum(as.integer(.audit_diag_true & eligible), na.rm = TRUE) / den else NA_real_
          } else NA_real_
    hse_tank_conditional_realized <- if (is_end_stage) {
            eligible <- herd_positive == 1L & coalesce(bulk_milk_selected, FALSE)
            den <- sum(eligible, na.rm = TRUE)
            if (den > 0L) sum(as.integer(.audit_diag_true & eligible), na.rm = TRUE) / den else NA_real_
          } else NA_real_
    hse_scenario_program_expected <- if (is_end_stage) {
            idx <- herd_positive == 1L
            if (any(idx)) mean(coalesce(expected_hse_scenario_program[idx], 0), na.rm = TRUE) else NA_real_
          } else NA_real_
    hse_scenario_program_realized <- if (is_end_stage) {
            den <- sum(herd_positive == 1L, na.rm = TRUE)
            if (den > 0L) sum(as.integer(.audit_diag_true), na.rm = TRUE) / den else NA_real_
          } else NA_real_
    hse_slaughter_conditional_expected <- if (is_end_stage) {
            idx <- herd_positive == 1L & coalesce(slaughter_total_used, 0L) > 0L
            if (any(idx)) mean(expected_hse_slaughter[idx], na.rm = TRUE) else NA_real_
          } else NA_real_
    hse_slaughter_conditional_realized <- if (is_end_stage) {
            den <- sum(herd_positive == 1L & coalesce(slaughter_total_used, 0L) > 0L, na.rm = TRUE)
            if (den > 0L) sum(as.integer(.audit_slaughter_true), na.rm = TRUE) / den else NA_real_
          } else NA_real_
    hse_slaughter_program_expected <- if (is_end_stage) {
            idx <- herd_positive == 1L
            if (any(idx)) mean(if_else(coalesce(slaughter_total_used, 0L) > 0L, coalesce(expected_hse_slaughter, 0), 0)[idx], na.rm = TRUE) else NA_real_
          } else NA_real_
    hse_slaughter_program_realized <- if (is_end_stage) {
            den <- sum(herd_positive == 1L, na.rm = TRUE)
            if (den > 0L) sum(as.integer(.audit_slaughter_true), na.rm = TRUE) / den else NA_real_
          } else NA_real_
    hse_whole_program_expected <- if (is_end_stage) {
            idx <- herd_positive == 1L
            if (any(idx)) mean(coalesce(expected_hse_whole_program[idx], 0), na.rm = TRUE) else NA_real_
          } else NA_real_
    hse_whole_program_realized <- if (is_end_stage) {
            den <- sum(herd_positive == 1L, na.rm = TRUE)
            if (den > 0L) sum(coalesce(program_true_detection_herd, 0L), na.rm = TRUE) / den else NA_real_
          } else NA_real_
    retest_TP_TP_herd <- sum(coalesce(retest_trp_TP_TP, 0), na.rm = TRUE)
    nb_bovins_abattus <- if (is_end_stage) sum(coalesce(total_kill_for_new_monitoring, 0), na.rm = TRUE) else 0
    nb_bovins_abattus_facturables <- if (is_end_stage) as.numeric(cull_cattle_payable) else 0
    total_anim_kill_monitoring <- nb_bovins_abattus
    herd_doublepos <- sum(coalesce(doublepos, 0), na.rm = TRUE)
    list(
      period = period,
      stage = stage,
      diagnostic_pathway = diagnostic_pathway,
      bulk_milk_enabled = bulk_milk_enabled,
      bulk_milk_program_mode = bulk_milk_program_mode,
      test_strategy = test_strategy,
      nb_herds = nb_herds,
      nb_positive_herds = nb_positive_herds,
      nb_infected_herds_all = nb_infected_herds_all,
      total_positive_anim = total_positive_anim,
      total_population_animals = total_population_animals,
      population_age_lt1 = population_age_lt1,
      population_age_1_2 = population_age_1_2,
      population_age_2_5 = population_age_2_5,
      population_age_5plus = population_age_5plus,
      infected_age_lt1_total = infected_age_lt1_total,
      infected_age_1_2_total = infected_age_1_2_total,
      infected_age_2_5_total = infected_age_2_5_total,
      infected_age_5plus_total = infected_age_5plus_total,
      mean_age_months_population = mean_age_months_population,
      selected_group = selected_group,
      nb_herds_selected_rotation = nb_herds_selected_rotation,
      nb_herds_selected = nb_herds_selected,
      nb_herds_tested = nb_herds_tested,
      nb_serology_herds_selected = nb_serology_herds_selected,
      nb_serology_herds_tested = nb_serology_herds_tested,
      nb_dairy_herds = nb_dairy_herds,
      nb_classic_eligible_herds = nb_classic_eligible_herds,
      nb_risk_eligible_herds = nb_risk_eligible_herds,
      nb_dairy_herds_selected = nb_dairy_herds_selected,
      nb_bulk_milk_herds_selected = nb_bulk_milk_herds_selected,
      nb_infected_herds_tested = nb_infected_herds_tested,
      nb_bovins_age_eligible_test1 = nb_bovins_age_eligible_test1,
      renewed_young_anim = renewed_young_anim,
      movement_source_refill_anim = movement_source_refill_anim,
      infected_destination_swap_anim = infected_destination_swap_anim,
      nb_new_positive_herds_import = nb_new_positive_herds_import,
      transported_infected_anim = transported_infected_anim,
      slaughter_requested_anim = slaughter_requested_anim,
      slaughter_capped_anim = slaughter_capped_anim,
      nb_bovins_abattoir = nb_bovins_abattoir,
      infected_slaughter_anim = infected_slaughter_anim,
      noninfected_slaughter_anim = noninfected_slaughter_anim,
      slaughter_TP_anim = slaughter_TP_anim,
      slaughter_FN_anim = slaughter_FN_anim,
      slaughter_FP_anim = slaughter_FP_anim,
      slaughter_TN_anim = slaughter_TN_anim,
      slaughter_pos_anim = slaughter_pos_anim,
      slaughter_pos_herd = slaughter_pos_herd,
      detected_slaughter_anim = detected_slaughter_anim,
      detected_slaughter_herd = detected_slaughter_herd,
      slaughter_TP_herd = slaughter_TP_herd,
      slaughter_FP_herd = slaughter_FP_herd,
      infected_herds_with_slaughter = infected_herds_with_slaughter,
      infected_anim_in_herds_with_slaughter = infected_anim_in_herds_with_slaughter,
      slaughter_fraction_infected_herds_detected = slaughter_fraction_infected_herds_detected,
      slaughter_fraction_infected_anim_arriving = slaughter_fraction_infected_anim_arriving,
      slaughter_true_detection_rate = slaughter_true_detection_rate,
      slaughter_false_positive_rate = slaughter_false_positive_rate,
      slaughter_observed_specificity = slaughter_observed_specificity,
      primary_sampled_animals = primary_sampled_animals,
      nb_vet_sampling_visits = nb_vet_sampling_visits,
      nb_individual_samples_collected = nb_individual_samples_collected,
      primary_test_units = primary_test_units,
      primary_positive_units = primary_positive_units,
      primary_TP_units = primary_TP_units,
      primary_FP_units = primary_FP_units,
      serology_primary_test_units = serology_primary_test_units,
      serology_primary_positive_units = serology_primary_positive_units,
      serology_primary_TP_units = serology_primary_TP_units,
      serology_primary_FP_units = serology_primary_FP_units,
      pool_n = pool_n,
      pool_positive_n = pool_positive_n,
      animals_in_positive_pools = animals_in_positive_pools,
      bulk_milk_tested = bulk_milk_tested,
      bulk_milk_positive = bulk_milk_positive,
      nb_bovins_test1 = nb_bovins_test1,
      test1_pos_anim = test1_pos_anim,
      test1_TP_anim = test1_TP_anim,
      test1_FP_anim = test1_FP_anim,
      nb_bovins_test2 = nb_bovins_test2,
      test2_pos_anim = test2_pos_anim,
      test2_TP_anim = test2_TP_anim,
      test2_FP_anim = test2_FP_anim,
      test1_pos_herd = test1_pos_herd,
      test1_TP_herd = test1_TP_herd,
      test1_FP_herd = test1_FP_herd,
      nb_herds_test2 = nb_herds_test2,
      test2_pos_herd = test2_pos_herd,
      test2_TP_herd = test2_TP_herd,
      test2_FP_herd = test2_FP_herd,
      final_diag_pos_anim = final_diag_pos_anim,
      final_diag_TP_anim = final_diag_TP_anim,
      final_diag_FP_anim = final_diag_FP_anim,
      final_diag_pos_herd = final_diag_pos_herd,
      final_diag_TP_herd = final_diag_TP_herd,
      final_diag_FP_herd = final_diag_FP_herd,
      final_diag_true_detection_herd = final_diag_true_detection_herd,
      cull_herds_diag_only = cull_herds_diag_only,
      cull_herds_slaughter_only = cull_herds_slaughter_only,
      cull_herds_both = cull_herds_both,
      cull_cattle_whole_herd_before_slaughter_exclusion = cull_cattle_whole_herd_before_slaughter_exclusion,
      cull_cattle_already_slaughtered_excluded = cull_cattle_already_slaughtered_excluded,
      cull_cattle_reactor_only = cull_cattle_reactor_only,
      cull_cattle_diag_only = cull_cattle_diag_only,
      cull_cattle_slaughter_triggered_before_exclusion = cull_cattle_slaughter_triggered_before_exclusion,
      cull_cattle_slaughter_triggered_excluded_already_slaughtered = cull_cattle_slaughter_triggered_excluded_already_slaughtered,
      cull_cattle_slaughter_triggered_payable = cull_cattle_slaughter_triggered_payable,
      cull_cattle_farm_payable = cull_cattle_farm_payable,
      cull_cattle_payable = cull_cattle_payable,
      expected_detected_infected_herds = expected_detected_infected_herds,
      herd_sensitivity_expected = herd_sensitivity_expected,
      herd_positive_rate_strategy_realized = herd_positive_rate_strategy_realized,
      herd_sensitivity_realized = herd_sensitivity_realized,
      hse_serology_conditional_expected = hse_serology_conditional_expected,
      hse_tank_conditional_expected = hse_tank_conditional_expected,
      hse_serology_conditional_realized = hse_serology_conditional_realized,
      hse_tank_conditional_realized = hse_tank_conditional_realized,
      hse_scenario_program_expected = hse_scenario_program_expected,
      hse_scenario_program_realized = hse_scenario_program_realized,
      hse_slaughter_conditional_expected = hse_slaughter_conditional_expected,
      hse_slaughter_conditional_realized = hse_slaughter_conditional_realized,
      hse_slaughter_program_expected = hse_slaughter_program_expected,
      hse_slaughter_program_realized = hse_slaughter_program_realized,
      hse_whole_program_expected = hse_whole_program_expected,
      hse_whole_program_realized = hse_whole_program_realized,
      retest_TP_TP_herd = retest_TP_TP_herd,
      nb_bovins_abattus = nb_bovins_abattus,
      nb_bovins_abattus_facturables = nb_bovins_abattus_facturables,
      total_anim_kill_monitoring = total_anim_kill_monitoring,
      herd_doublepos = herd_doublepos
    )
  })
  out <- tibble::as_tibble(c(list(rep_id = rep_id_value), summary_values))


  # Une répétition entièrement assainie ne doit pas disparaître des statistiques.
  # On réintroduit donc explicitement toutes les répétitions attendues avec des
  # comptes à zéro, tout en laissant les taux sans dénominateur à NA.
  rate_cols <- c(
    "herd_sensitivity_expected",
    "herd_positive_rate_strategy_realized",
    "herd_sensitivity_realized",
    "hse_serology_conditional_expected", "hse_tank_conditional_expected",
    "hse_serology_conditional_realized", "hse_tank_conditional_realized",
    "hse_scenario_program_expected", "hse_scenario_program_realized",
    "hse_slaughter_conditional_expected", "hse_slaughter_conditional_realized",
    "hse_slaughter_program_expected", "hse_slaughter_program_realized",
    "hse_whole_program_expected", "hse_whole_program_realized",
    "slaughter_fraction_infected_herds_detected",
    "slaughter_fraction_infected_anim_arriving",
    "slaughter_true_detection_rate",
    "slaughter_false_positive_rate",
    "slaughter_observed_specificity"
  )
  meta_cols <- c("rep_id", "period", "stage", "selected_group", "diagnostic_pathway", "bulk_milk_enabled", "bulk_milk_program_mode", "test_strategy")

  out <- tibble(rep_id = seq_len(as.integer(params$n_rep))) %>%
    left_join(out, by = "rep_id") %>%
    mutate(
      period = period_value,
      stage = stage_value,
      selected_group = selected_group_value,
      diagnostic_pathway = params$diagnostic_pathway %||% "individual",
      bulk_milk_enabled = isTRUE(params$enable_bulk_milk),
      bulk_milk_program_mode = if (isTRUE(params$enable_bulk_milk)) resolve_bulk_milk_program_mode(params) else "not_used",
      test_strategy = if (identical(params$diagnostic_pathway %||% "individual", "individual")) params$test_strategy %||% "series" else "series"
    )

  zero_cols <- setdiff(names(out), c(meta_cols, rate_cols))
  out <- out %>%
    mutate(across(all_of(zero_cols), ~coalesce(.x, 0))) %>%
    mutate(
      proportion_herds_selected_rotation = if_else(nb_classic_eligible_herds > 0, nb_herds_selected_rotation / nb_classic_eligible_herds, 0),
      proportion_herds_selected = if_else(nb_herds > 0, nb_herds_selected / nb_herds, 0),
      proportion_herds_tested = if_else(nb_herds > 0, nb_herds_tested / nb_herds, 0)
    ) %>%
    relocate(period, stage, rep_id)

  out
}


summary_table_one_rep_verified <- function(data, period, stage, params, verify_reference = FALSE) {
  fast <- summary_table_one_rep_candidate(data, period, stage, params)
  if (isTRUE(verify_reference)) {
    ref <- summary_table(data, period, stage, params)
    cmp <- all.equal(ref, fast, tolerance = 0, check.attributes = TRUE)
    if (!isTRUE(cmp)) {
      detail <- paste(as.character(cmp), collapse = "; ")
      stop(
        paste0(
          "Internal safety error: optimized annual summary differs from the validated reference on the first real dataset. ",
          detail
        ),
        call. = FALSE
      )
    }
  }
  fast
}


# Ajoute les coûts après la fin complète de la simulation épidémiologique.
# Le flux aléatoire économique est ainsi indépendant des tirages du modèle.
add_costs_to_summaries <- function(all_summaries, params) {
  is_end_stage <- all_summaries$stage == "end"
  slaughter_unit_cost <- numeric(nrow(all_summaries))
  slaughter_total_cost <- numeric(nrow(all_summaries))

  if (any(is_end_stage)) {
    gross_cull <- as.numeric(all_summaries$nb_bovins_abattus)
    payable_cull <- as.numeric(all_summaries$nb_bovins_abattus_facturables)
    bad_cull <- is_end_stage & (
      !is.finite(gross_cull) | !is.finite(payable_cull) |
        gross_cull < 0 | payable_cull < 0 | payable_cull > gross_cull + 1e-9
    )
    if (any(bad_cull, na.rm = TRUE)) {
      stop("Internal cost audit error: payable surveillance-related culling count is inconsistent with the biological culling count.", call. = FALSE)
    }

    # Flux économique séparé du moteur épidémiologique. Chaque year × répétition
    # possède son propre sous-flux RNG, déterminé uniquement par master_seed,
    # rep_id et period. Ainsi, une stratégie qui abat davantage d'animaux dans une
    # ligne ne décale pas les tirages économiques des lignes suivantes. Cette
    # construction fournit aussi des common random numbers plus propres entre
    # stratégies lors de la comparaison coût–HSe.
    end_rows <- which(is_end_stage)
    payable_end <- as.numeric(all_summaries$nb_bovins_abattus_facturables[end_rows])
    if (any(!is.finite(payable_end) | payable_end < 0)) {
      stop("Internal cost audit error: invalid number of cattle charged for surveillance-related culling.", call. = FALSE)
    }

    if (identical(params$cost_bovine_slaughtered_dist %||% "fixe", "fixe")) {
      # Exact vectorized equivalent of draw_bovine_slaughter_cost_summary() in
      # deterministic mode. No random number is drawn in the original function.
      unit_cost <- as.numeric(params$cost_bovine_slaughtered)
      slaughter_total_cost[end_rows] <- payable_end * unit_cost
      slaughter_unit_cost[end_rows] <- ifelse(payable_end > 0, unit_cost, 0)
    } else {
      for (j in seq_along(end_rows)) {
        idx <- end_rows[[j]]
        rep_i <- suppressWarnings(as.integer(all_summaries$rep_id[idx]))
        period_i <- suppressWarnings(as.integer(all_summaries$period[idx]))
        if (!is.finite(rep_i) || !is.finite(period_i)) {
          stop("Internal cost error: missing repetition or period for an end-stage row.", call. = FALSE)
        }
        set.seed(core_seed(params$master_seed, rep_i, period_i, 9001L))
        cost_draw <- draw_bovine_slaughter_cost_summary(payable_end[[j]], params)
        slaughter_total_cost[idx] <- cost_draw$total
        slaughter_unit_cost[idx] <- cost_draw$mean
      }
    }
  }

  all_summaries %>%
    mutate(
      currency = resolve_currency_code(params$currency_code %||% "EUR"),
      cost_test1_total = if_else(stage == "end", serology_primary_test_units * as.numeric(params$cost_test1), 0),
      cost_bulk_milk_total = if_else(stage == "end", bulk_milk_tested * as.numeric(params$cost_bulk_milk %||% 0), 0),
      cost_test2_total = if_else(stage == "end", nb_bovins_test2 * as.numeric(params$cost_test2), 0),
      cost_testing_total = cost_test1_total + cost_bulk_milk_total + cost_test2_total,
      cost_vet_transport_total = if_else(
        stage == "end", nb_vet_sampling_visits * as.numeric(params$cost_vet_transport %||% 0), 0
      ),
      cost_sample_collection_total = if_else(
        stage == "end", nb_individual_samples_collected * as.numeric(params$cost_sample_collection %||% 0), 0
      ),
      cost_sampling_operations_total = cost_vet_transport_total + cost_sample_collection_total,
      cost_bovine_slaughtered_unit = slaughter_unit_cost,
      cost_bovins_abattus_total = slaughter_total_cost,
      cost_culling_total = slaughter_total_cost,
      cost_culling_slaughterhouse_total = if_else(
        stage == "end",
        slaughter_unit_cost * as.numeric(cull_cattle_slaughter_triggered_payable),
        0
      ),
      cost_culling_farm_total = if_else(
        stage == "end",
        slaughter_unit_cost * as.numeric(cull_cattle_farm_payable),
        0
      ),
      cost_culling_reactor_only_total = if_else(
        stage == "end",
        slaughter_unit_cost * as.numeric(cull_cattle_reactor_only),
        0
      ),
      cost_total = cost_testing_total + cost_sampling_operations_total + cost_bovins_abattus_total,
      cost_reconciliation_error = cost_total - (
        cost_test1_total + cost_bulk_milk_total + cost_test2_total +
          cost_vet_transport_total + cost_sample_collection_total + cost_bovins_abattus_total
      )
    )
}

safe_stat <- function(x, fun) {
  x <- x[is.finite(x)]
  if (length(x) == 0L) return(NA_real_)
  as.numeric(fun(x))
}

safe_quantile <- function(x, p) {
  x <- x[is.finite(x)]
  if (length(x) == 0L) return(NA_real_)
  as.numeric(quantile(x, p, names = FALSE))
}

annual_outputs_table <- function(all_summaries) {
  annual_vars <- c(
    "nb_herds_selected_rotation", "proportion_herds_selected_rotation", "nb_herds_selected", "proportion_herds_selected",
    "nb_herds_tested", "proportion_herds_tested", "nb_serology_herds_selected", "nb_serology_herds_tested", "nb_classic_eligible_herds", "nb_risk_eligible_herds",
    "nb_dairy_herds", "nb_dairy_herds_selected", "nb_bulk_milk_herds_selected",
    "nb_infected_herds_tested", "expected_detected_infected_herds",
    "herd_sensitivity_expected", "herd_positive_rate_strategy_realized", "herd_sensitivity_realized",
    "hse_serology_conditional_expected", "hse_tank_conditional_expected",
    "hse_serology_conditional_realized", "hse_tank_conditional_realized",
    "hse_scenario_program_expected", "hse_scenario_program_realized",
    "hse_slaughter_conditional_expected", "hse_slaughter_conditional_realized",
    "hse_slaughter_program_expected", "hse_slaughter_program_realized",
    "hse_whole_program_expected", "hse_whole_program_realized",
    "nb_new_positive_herds_import", "transported_infected_anim",
    "nb_bovins_age_eligible_test1", "renewed_young_anim",
    "movement_source_refill_anim", "infected_destination_swap_anim",
    "primary_sampled_animals", "nb_vet_sampling_visits", "nb_individual_samples_collected",
    "primary_test_units", "primary_positive_units",
    "primary_TP_units", "primary_FP_units", "serology_primary_test_units",
    "serology_primary_positive_units", "serology_primary_TP_units", "serology_primary_FP_units",
    "pool_n", "pool_positive_n",
    "animals_in_positive_pools", "bulk_milk_tested", "bulk_milk_positive",
    "nb_bovins_test1", "test1_pos_anim", "test1_TP_anim", "test1_FP_anim",
    "nb_bovins_test2", "nb_herds_test2", "test2_pos_anim", "test2_TP_anim", "test2_FP_anim",
    "final_diag_pos_anim", "final_diag_TP_anim", "final_diag_FP_anim",
    "final_diag_pos_herd", "final_diag_TP_herd", "final_diag_FP_herd",
    "final_diag_true_detection_herd",
    "cull_herds_diag_only", "cull_herds_slaughter_only", "cull_herds_both",
    "cull_cattle_whole_herd_before_slaughter_exclusion",
    "cull_cattle_already_slaughtered_excluded", "cull_cattle_reactor_only",
    "cull_cattle_diag_only", "cull_cattle_slaughter_triggered_before_exclusion",
    "cull_cattle_slaughter_triggered_excluded_already_slaughtered",
    "cull_cattle_slaughter_triggered_payable", "cull_cattle_farm_payable",
    "cull_cattle_payable", "nb_bovins_abattus", "nb_bovins_abattus_facturables",
    "slaughter_requested_anim", "slaughter_capped_anim",
    "nb_bovins_abattoir", "infected_slaughter_anim", "noninfected_slaughter_anim",
    "slaughter_TP_anim", "slaughter_FN_anim", "slaughter_FP_anim", "slaughter_TN_anim",
    "slaughter_pos_anim", "slaughter_pos_herd", "detected_slaughter_anim", "detected_slaughter_herd",
    "slaughter_TP_herd", "slaughter_FP_herd",
    "infected_herds_with_slaughter", "infected_anim_in_herds_with_slaughter",
    "slaughter_fraction_infected_herds_detected", "slaughter_fraction_infected_anim_arriving",
    "slaughter_true_detection_rate", "slaughter_false_positive_rate", "slaughter_observed_specificity",
    "cost_test1_total", "cost_bulk_milk_total", "cost_test2_total", "cost_testing_total",
    "cost_vet_transport_total", "cost_sample_collection_total", "cost_sampling_operations_total",
    "cost_bovine_slaughtered_unit", "cost_bovins_abattus_total",
    "cost_culling_total", "cost_culling_slaughterhouse_total", "cost_culling_farm_total",
    "cost_culling_reactor_only_total",
    "cost_total", "cost_reconciliation_error"
  )

  all_summaries %>%
    filter(stage == "end") %>%
    group_by(period) %>%
    summarise(
      selected_group = dplyr::first(selected_group),
      diagnostic_pathway = dplyr::first(diagnostic_pathway),
      test_strategy = dplyr::first(test_strategy),
      currency = dplyr::first(currency),
      across(
        all_of(annual_vars),
        list(
          median = ~safe_stat(.x, median),
          mean = ~safe_stat(.x, mean),
          min = ~safe_stat(.x, min),
          p25 = ~safe_quantile(.x, 0.25),
          p75 = ~safe_quantile(.x, 0.75),
          max = ~safe_stat(.x, max)
        ),
        .names = "{.col}_{.fn}"
      ),
      .groups = "drop"
    )
}

# =====================================================================
# Tables détaillées des résultats des tests, exportées dans Excel
# Une ligne correspond à une year simulatede et à une répétition.
# =====================================================================

english_result_table <- function(x) {
  if (is.null(x)) return(x)
  nm <- names(x)
  exact <- c(
    Annee = "Year",
    Repetition = "Repetition",
    Groupe_teste = "Rotation_group",
    Mode_programme_diagnostique = "Diagnostic_programme_mode",
    Methode_testing_classique = "Conventional_testing_method",
    Lait_de_tank_active = "Bulk_milk_surveillance_enabled",
    Strategie_testing_classique = "Conventional_testing_strategy",
    VP = "TP",
    Controle_positifs_VP_plus_FP = "Check_positives_equal_TP_plus_FP",
    Controle_confirmes_inclus_dans_VP = "Check_confirmed_included_in_TP"
  )
  hit <- match(nm, names(exact), nomatch = 0L)
  nm[hit > 0L] <- unname(exact[hit])
  replacements <- c(
    "Troupeaux" = "Herds",
    "troupeaux" = "herds",
    "Bovins" = "Cattle",
    "bovins" = "cattle",
    "Animaux" = "Animals",
    "animaux" = "animals",
    "Unites" = "Units",
    "Laits_de_tank" = "Bulk_milk_samples",
    "laits_de_tank" = "bulk_milk_samples",
    "testing_classique" = "conventional_testing",
    "Methode" = "Method",
    "methode" = "method",
    "Groupe" = "Group",
    "groupe" = "group",
    "eligibles" = "eligible",
    "eligible" = "eligible",
    "selectionnes" = "selected",
    "selectionne" = "selected",
    "effectivement_testes" = "actually_tested",
    "testes" = "tested",
    "preleves" = "sampled",
    "positifs" = "positive",
    "positif" = "positive",
    "infectes" = "infected",
    "non_infectes" = "non_infected",
    "noninfectes" = "non_infected",
    "resultat" = "result",
    "combine" = "combined",
    "confirmee" = "confirmed",
    "confirmees" = "confirmed",
    "population" = "population",
    "rotation_classique" = "conventional_rotation",
    "risque" = "risk",
    "analysees" = "tested",
    "analyses" = "tested",
    "attendue" = "expected",
    "realisee" = "simulated",
    "realisees" = "simulated",
    "conditionnelle" = "conditional",
    "programme_complet" = "whole_programme",
    "scenario" = "scenario",
    "serologie" = "serology",
    "lait_tank" = "bulk_milk",
    "abattoir" = "slaughterhouse",
    "abattus" = "culled",
    "Nombre" = "Number",
    "nombre" = "number",
    "Controle" = "Check",
    "controle" = "check",
    "cout" = "cost",
    "deplacements_veterinaires" = "veterinary_travel",
    "prises_echantillons" = "sample_collection",
    "individuel" = "individual",
    "detection" = "detection"
  )
  for (src in names(replacements)) nm <- gsub(src, replacements[[src]], nm, fixed = TRUE)
  # Standard epidemiological abbreviations in English.
  nm <- gsub("(^|_)VP($|_)", "\\1TP\\2", nm, perl = TRUE)
  nm <- gsub("(^|_)VN($|_)", "\\1TN\\2", nm, perl = TRUE)
  names(x) <- nm
  x
}

make_animaux_test1_table <- function(all_summaries) {
  all_summaries %>%
    filter(stage == "end") %>%
    transmute(
      Annee = period,
      Repetition = rep_id,
      Groupe_teste = selected_group,
      Troupeaux_selectionnes = nb_serology_herds_selected,
      Troupeaux_testes = nb_serology_herds_tested,
      Bovins_dans_fourchette_age = nb_bovins_age_eligible_test1,
      Bovins_testes = nb_bovins_test1,
      Bovins_positifs = test1_pos_anim,
      VP = test1_TP_anim,
      FP = test1_FP_anim,
      Controle_positifs_VP_plus_FP = test1_pos_anim == test1_TP_anim + test1_FP_anim
    ) %>%
    arrange(Annee, Repetition)
}

make_troupeaux_test1_table <- function(all_summaries) {
  all_summaries %>%
    filter(stage == "end") %>%
    transmute(
      Annee = period,
      Repetition = rep_id,
      Groupe_teste = selected_group,
      Troupeaux_selectionnes = nb_serology_herds_selected,
      Troupeaux_testes = nb_serology_herds_tested,
      Troupeaux_resultat_positif = test1_pos_herd,
      Troupeaux_infectes_resultat_positif = test1_TP_herd,
      Troupeaux_non_infectes_resultat_positif = test1_FP_herd,
      Controle_positifs_VP_plus_FP =
        test1_pos_herd == test1_TP_herd + test1_FP_herd
    ) %>%
    arrange(Annee, Repetition)
}

make_animaux_test2_table <- function(all_summaries) {
  all_summaries %>%
    filter(stage == "end") %>%
    transmute(
      Annee = period,
      Repetition = rep_id,
      Mode_programme_diagnostique = case_when(
        !bulk_milk_enabled ~ "Conventional testing only",
        bulk_milk_program_mode == "bulk_only" ~ "Bulk milk only",
        TRUE ~ "Bulk milk + conventional testing"
      ),
      Methode_testing_classique = if_else(
        bulk_milk_enabled & bulk_milk_program_mode == "bulk_only",
        "Not used",
        recode(
          diagnostic_pathway,
          individual = "Individual",
          sample_pool = "Sample pools",
          .default = diagnostic_pathway
        )
      ),
      Lait_de_tank_active = bulk_milk_enabled,
      Strategie_testing_classique = if_else(
        bulk_milk_enabled & bulk_milk_program_mode == "bulk_only",
        "Not used",
        if_else(
          diagnostic_pathway == "individual",
          if_else(test_strategy == "parallel", "Parallel", "Series"),
          "Positive pool → individual Test 2"
        )
      ),
      Groupe_teste = selected_group,
      Troupeaux_testes = nb_herds_test2,
      Bovins_testes = nb_bovins_test2,
      Bovins_positifs = test2_pos_anim,
      VP = test2_TP_anim,
      FP = test2_FP_anim,
      Controle_positifs_VP_plus_FP = test2_pos_anim == test2_TP_anim + test2_FP_anim
    ) %>%
    arrange(Annee, Repetition)
}

make_troupeaux_test2_table <- function(all_summaries) {
  all_summaries %>%
    filter(stage == "end") %>%
    transmute(
      Annee = period,
      Repetition = rep_id,
      Mode_programme_diagnostique = case_when(
        !bulk_milk_enabled ~ "Conventional testing only",
        bulk_milk_program_mode == "bulk_only" ~ "Bulk milk only",
        TRUE ~ "Bulk milk + conventional testing"
      ),
      Methode_testing_classique = if_else(
        bulk_milk_enabled & bulk_milk_program_mode == "bulk_only",
        "Not used",
        recode(
          diagnostic_pathway,
          individual = "Individual",
          sample_pool = "Sample pools",
          .default = diagnostic_pathway
        )
      ),
      Lait_de_tank_active = bulk_milk_enabled,
      Strategie_testing_classique = if_else(
        bulk_milk_enabled & bulk_milk_program_mode == "bulk_only",
        "Not used",
        if_else(
          diagnostic_pathway == "individual",
          if_else(test_strategy == "parallel", "Parallel", "Series"),
          "Positive pool → individual Test 2"
        )
      ),
      Groupe_teste = selected_group,
      Troupeaux_testes = nb_herds_test2,
      Troupeaux_resultat_positif = test2_pos_herd,
      Troupeaux_infectes_resultat_positif = test2_TP_herd,
      Troupeaux_non_infectes_resultat_positif = test2_FP_herd,
      Controle_positifs_VP_plus_FP =
        test2_pos_herd == test2_TP_herd + test2_FP_herd
    ) %>%
    arrange(Annee, Repetition)
}


make_animaux_diagnostic_final_table <- function(all_summaries) {
  all_summaries %>%
    filter(stage == "end") %>%
    transmute(
      Annee = period,
      Repetition = rep_id,
      Mode_programme_diagnostique = case_when(
        !bulk_milk_enabled ~ "Conventional testing only",
        bulk_milk_program_mode == "bulk_only" ~ "Bulk milk only",
        TRUE ~ "Bulk milk + conventional testing"
      ),
      Methode_testing_classique = if_else(
        bulk_milk_enabled & bulk_milk_program_mode == "bulk_only",
        "Not used",
        recode(
          diagnostic_pathway,
          individual = "Individual",
          sample_pool = "Sample pools",
          .default = diagnostic_pathway
        )
      ),
      Lait_de_tank_active = bulk_milk_enabled,
      Strategie_testing_classique = if_else(
        bulk_milk_enabled & bulk_milk_program_mode == "bulk_only",
        "Not used",
        if_else(
          diagnostic_pathway == "individual",
          if_else(test_strategy == "parallel", "Parallel", "Series"),
          "Positive pool → individual Test 2"
        )
      ),
      Groupe_teste = selected_group,
      Troupeaux_testes = nb_herds_tested,
      Bovins_testes = nb_bovins_test2,
      Bovins_positifs = final_diag_pos_anim,
      VP = final_diag_TP_anim,
      FP = final_diag_FP_anim,
      Controle_positifs_VP_plus_FP = final_diag_pos_anim == final_diag_TP_anim + final_diag_FP_anim
    ) %>%
    arrange(Annee, Repetition)
}

make_troupeaux_diagnostic_final_table <- function(all_summaries) {
  all_summaries %>%
    filter(stage == "end") %>%
    transmute(
      Annee = period,
      Repetition = rep_id,
      Mode_programme_diagnostique = case_when(
        !bulk_milk_enabled ~ "Conventional testing only",
        bulk_milk_program_mode == "bulk_only" ~ "Bulk milk only",
        TRUE ~ "Bulk milk + conventional testing"
      ),
      Methode_testing_classique = if_else(
        bulk_milk_enabled & bulk_milk_program_mode == "bulk_only",
        "Not used",
        recode(
          diagnostic_pathway,
          individual = "Individual",
          sample_pool = "Sample pools",
          .default = diagnostic_pathway
        )
      ),
      Lait_de_tank_active = bulk_milk_enabled,
      Strategie_testing_classique = if_else(
        bulk_milk_enabled & bulk_milk_program_mode == "bulk_only",
        "Not used",
        if_else(
          diagnostic_pathway == "individual",
          if_else(test_strategy == "parallel", "Parallel", "Series"),
          "Positive pool → individual Test 2"
        )
      ),
      Groupe_teste = selected_group,
      Troupeaux_testes = nb_herds_tested,
      Troupeaux_resultat_combine_positif = final_diag_pos_herd,
      Troupeaux_infectes_resultat_combine_positif = final_diag_TP_herd,
      Troupeaux_non_infectes_resultat_combine_positif = final_diag_FP_herd,
      Troupeaux_infection_confirmee = final_diag_true_detection_herd,
      Controle_positifs_VP_plus_FP =
        final_diag_pos_herd == final_diag_TP_herd + final_diag_FP_herd,
      Controle_confirmes_inclus_dans_VP =
        final_diag_true_detection_herd <= final_diag_TP_herd
    ) %>%
    arrange(Annee, Repetition)
}


# =====================================================================
# Graphiques des résultats des tests
# Les courbes représentent la médiane calculée entre les répétitions.
# =====================================================================



make_primary_diagnostic_table <- function(all_summaries) {
  all_summaries %>%
    filter(stage == "end") %>%
    transmute(
      Annee = period,
      Repetition = rep_id,
      Mode_programme_diagnostique = case_when(
        !bulk_milk_enabled ~ "Conventional testing only",
        bulk_milk_program_mode == "bulk_only" ~ "Bulk milk only",
        TRUE ~ "Bulk milk + conventional testing"
      ),
      Methode_testing_classique = if_else(
        bulk_milk_enabled & bulk_milk_program_mode == "bulk_only",
        "Not used",
        recode(
          diagnostic_pathway,
          individual = "Individual",
          sample_pool = "Sample pools",
          .default = diagnostic_pathway
        )
      ),
      Lait_de_tank_active = bulk_milk_enabled,
      Troupeaux_eligibles_testing_classique = nb_classic_eligible_herds,
      Troupeaux_rotation_classique = if_else(
        bulk_milk_enabled & bulk_milk_program_mode == "bulk_only",
        0L, nb_herds_selected_rotation
      ),
      Troupeaux_eligibles_risque = nb_risk_eligible_herds,
      Troupeaux_selectionnes_testing_classique = nb_serology_herds_selected,
      Troupeaux_effectivement_testes_testing_classique = nb_serology_herds_tested,
      Troupeaux_effectivement_testes_tous_programmes = nb_herds_tested,
      Bovins_eligibles = nb_bovins_age_eligible_test1,
      Bovins_preleves_testing_classique = primary_sampled_animals,
      Unites_analysees_testing_classique = serology_primary_test_units,
      Unites_positives_testing_classique = serology_primary_positive_units,
      Unites_VP_testing_classique = serology_primary_TP_units,
      Unites_FP_testing_classique = serology_primary_FP_units,
      Pools_tested = pool_n,
      Positive_pools = pool_positive_n,
      Bovins_dans_pools_positifs = animals_in_positive_pools,
      Troupeaux_laitiers_population = nb_dairy_herds,
      Troupeaux_laitiers_selectionnes = nb_bulk_milk_herds_selected,
      Laits_de_tank_analyses = bulk_milk_tested,
      Laits_de_tank_positifs = bulk_milk_positive,
      Bovins_testes_Test2 = nb_bovins_test2,
      Bovins_positifs_Test2 = test2_pos_anim,
      VP_Test2 = test2_TP_anim,
      FP_Test2 = test2_FP_anim
    ) %>%
    arrange(Annee, Repetition)
}

plot_primary_diagnostic <- function(data) {
  plot_data <- data %>%
    select(
      Annee, Repetition,
      Unites_analysees_testing_classique,
      Unites_positives_testing_classique,
      Unites_VP_testing_classique,
      Unites_FP_testing_classique
    ) %>%
    pivot_longer(-c(Annee, Repetition), names_to = "Indicateur", values_to = "Value") %>%
    mutate(
      Indicateur = recode(
        Indicateur,
        Unites_analysees_testing_classique = "Units tested — conventional testing",
        Unites_positives_testing_classique = "Positive units — conventional testing",
        Unites_VP_testing_classique = "TP units — conventional testing",
        Unites_FP_testing_classique = "FP units — conventional testing"
      )
    )

  ggplot(plot_data, aes(x = factor(Annee), y = Value)) +
    geom_boxplot(outlier.alpha = 0.65, width = 0.70) +
    facet_wrap(~Indicateur, scales = "free_y", ncol = 2) +
    labs(
      x = NULL, y = "Number of units",
      title = "Primary step of conventional testing",
      subtitle = "A unit is one animal in individual testing and one pool in pooled testing."
    ) +
    theme_minimal(base_size = 14) +
    theme(plot.title = element_text(face = "bold"), strip.text = element_text(face = "bold"))
}

plot_bulk_milk_diagnostic <- function(data) {
  plot_data <- data %>%
    select(Annee, Repetition, Laits_de_tank_analyses, Laits_de_tank_positifs) %>%
    pivot_longer(-c(Annee, Repetition), names_to = "Indicateur", values_to = "Value") %>%
    mutate(
      Indicateur = recode(
        Indicateur,
        Laits_de_tank_analyses = "Bulk-milk samples tested",
        Laits_de_tank_positifs = "Positive bulk-milk samples"
      )
    )
  ggplot(plot_data, aes(x = factor(Annee), y = Value)) +
    geom_boxplot(outlier.alpha = 0.65, width = 0.70) +
    facet_wrap(~Indicateur, scales = "free_y", ncol = 1) +
    labs(
      x = NULL, y = "Number of herds",
      title = "Bulk-milk surveillance",
      subtitle = "One bulk-milk sample is tested per selected dairy herd."
    ) +
    theme_minimal(base_size = 14) +
    theme(plot.title = element_text(face = "bold"), strip.text = element_text(face = "bold"))
}

make_herd_sensitivity_table <- function(all_summaries) {
  all_summaries %>%
    filter(stage == "end") %>%
    transmute(
      Annee = period,
      Repetition = rep_id,
      Mode_programme_diagnostique = case_when(
        !bulk_milk_enabled ~ "Conventional testing only",
        bulk_milk_program_mode == "bulk_only" ~ "Bulk milk only",
        TRUE ~ "Bulk milk + conventional testing"
      ),
      Methode_testing_classique = if_else(
        bulk_milk_enabled & bulk_milk_program_mode == "bulk_only",
        "Not used",
        recode(
          diagnostic_pathway,
          individual = "Individual",
          sample_pool = "Sample pools",
          .default = diagnostic_pathway
        )
      ),
      Lait_de_tank_active = bulk_milk_enabled,
      Strategie_testing_classique = if_else(
        bulk_milk_enabled & bulk_milk_program_mode == "bulk_only",
        "Not used",
        if_else(
          diagnostic_pathway == "individual",
          if_else(test_strategy == "parallel", "Parallel", "Series"),
          "Positive pool → individual Test 2"
        )
      ),
      Troupeaux_infectes_population = nb_infected_herds_all,
      Troupeaux_infectes_effectivement_testes = nb_infected_herds_tested,
      Nombre_attendu_troupeaux_detectes_diagnostic = expected_detected_infected_herds,
      HSe_diagnostique_attendue_conditionnelle = herd_sensitivity_expected,
      Troupeaux_infectes_effectivement_detectes = final_diag_true_detection_herd,
      HSe_realisee_conditionnelle_diagnostic = herd_sensitivity_realized,
      HSe_serologie_attendue_conditionnelle = hse_serology_conditional_expected,
      HSe_lait_tank_attendue_conditionnelle = hse_tank_conditional_expected,
      HSe_serologie_realisee_conditionnelle = hse_serology_conditional_realized,
      HSe_lait_tank_realisee_conditionnelle = hse_tank_conditional_realized,
      HSe_scenario_attendue_population_infectee = hse_scenario_program_expected,
      HSe_scenario_realisee_population_infectee = hse_scenario_program_realized,
      HSe_abattoir_attendue_conditionnelle = hse_slaughter_conditional_expected,
      HSe_abattoir_realisee_conditionnelle = hse_slaughter_conditional_realized,
      HSe_abattoir_attendue_population_infectee = hse_slaughter_program_expected,
      HSe_abattoir_realisee_population_infectee = hse_slaughter_program_realized,
      HSe_programme_complet_attendue = hse_whole_program_expected,
      HSe_programme_complet_realisee = hse_whole_program_realized,
      Troupeaux_detectes_scenario = final_diag_true_detection_herd,
      Troupeaux_detectes_abattoir = detected_slaughter_herd,
      Troupeaux_detectes_programme_complet = final_diag_true_detection_herd + detected_slaughter_herd - herd_doublepos,
      Troupeaux_infectes_resultat_positif_avant_confirmation = final_diag_TP_herd,
      Proportion_resultat_positif_avant_confirmation = herd_positive_rate_strategy_realized,
      Controle_HSe_diagnostique_attendue_bornee =
        is.na(herd_sensitivity_expected) |
          (herd_sensitivity_expected >= 0 & herd_sensitivity_expected <= 1),
      Controle_HSe_realisee_bornee =
        is.na(hse_whole_program_realized) |
          (hse_whole_program_realized >= 0 & hse_whole_program_realized <= 1),
      Controle_detection_realisee =
        final_diag_true_detection_herd <= nb_infected_herds_tested
    ) %>%
    arrange(Annee, Repetition)
}

plot_herd_sensitivity <- function(data, kind = c("expected", "simulated"),
                                  scope = c("all", "whole")) {
  # Presentation-only: expected HSe and realised detections must not be conflated.
  kind <- match.arg(kind)
  scope <- match.arg(scope)
  cols <- if (identical(kind, "expected")) {
    c(HSe_scenario_attendue_population_infectee = "Diagnostic surveillance",
      HSe_abattoir_attendue_population_infectee = "Slaughterhouse surveillance",
      HSe_programme_complet_attendue = "Whole surveillance programme")
  } else {
    c(HSe_scenario_realisee_population_infectee = "Diagnostic surveillance",
      HSe_abattoir_realisee_population_infectee = "Slaughterhouse surveillance",
      HSe_programme_complet_realisee = "Whole surveillance programme")
  }
  if (identical(scope, "whole")) cols <- tail(cols, 1L)
  required <- c("Annee", "Repetition", names(cols))
  if (!all(required %in% names(data))) {
    return(ggplot() + annotate("text", x = 0, y = 0,
      label = "Herd surveillance sensitivity data are unavailable.") +
      xlim(-1, 1) + ylim(-1, 1) + theme_void())
  }
  plot_data <- data %>%
    select(Annee, Repetition, all_of(names(cols))) %>%
    pivot_longer(cols = all_of(names(cols)), names_to = "Indicator", values_to = "Value") %>%
    filter(is.finite(Value)) %>%
    mutate(Indicator = factor(Indicator, levels = names(cols), labels = unname(cols)))
  if (nrow(plot_data) == 0L) {
    return(ggplot() + annotate("text", x = 0, y = 0,
      label = "No infected herds in the denominator: sensitivity is undefined.") +
      xlim(-1, 1) + ylim(-1, 1) + theme_void())
  }
  label <- if (identical(kind, "expected")) {
    "Expected herd sensitivity (HSe)"
  } else {
    "Simulated herd detection (realised HSe)"
  }
  subtitle <- if (identical(kind, "expected")) {
    "Modelled probability that an infected herd is detected; includes untested infected herds."
  } else {
    "Proportion of infected herds actually detected; only repetitions with infected herds are shown."
  }
  chart <- ggplot(plot_data, aes(x = factor(Annee), y = Value)) +
    geom_boxplot(outlier.alpha = 0.60, width = 0.62, na.rm = TRUE) +
    scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.1),
                       labels = scales::percent_format(accuracy = 1)) +
    labs(x = "Simulation year", y = if (identical(kind, "expected"))
         "Expected herd detection probability" else "Infected herds detected (%)",
         title = label, subtitle = subtitle) +
    theme_minimal(base_size = 13) +
    theme(plot.title = element_text(face = "bold"),
          strip.text = element_text(face = "bold"),
          axis.text.x = element_text(size = 10),
          plot.margin = margin(12, 16, 14, 12))
  if (identical(scope, "all")) chart <- chart + facet_wrap(~Indicator, ncol = 1)
  chart
}


plot_resultats_test <- function(data, niveau = c("animaux", "herds"), numero_test = 1) {
  niveau <- match.arg(niveau)

  if (niveau == "animaux") {
    required_cols <- c("Annee", "Repetition", "Bovins_testes", "Bovins_positifs", "VP", "FP")
    missing_cols <- setdiff(required_cols, names(data))
    if (length(missing_cols) > 0L) {
      stop(
        paste0("Internal plotting error: missing animal-test column(s): ", paste(missing_cols, collapse = ", "), "."),
        call. = FALSE
      )
    }
    plot_data <- data %>%
      select(Annee, Repetition, Bovins_testes, Bovins_positifs, VP, FP) %>%
      pivot_longer(
        cols = c(Bovins_testes, Bovins_positifs, VP, FP),
        names_to = "Indicateur",
        values_to = "Value"
      ) %>%
      mutate(
        Indicateur = recode(
          Indicateur,
          Bovins_testes = "Cattle tested",
          Bovins_positifs = "Positive cattle (TP + FP)",
          VP = "True positives",
          FP = "False positives"
        )
      )

    y_label <- "Number of cattle"
    titre <- if (identical(as.character(numero_test), "final")) {
      "Test 1 + Test 2 strategy result at animal level"
    } else {
      paste0("Test results ", numero_test, " at animal level")
    }

  } else {
    is_combined <- identical(as.character(numero_test), "final")

    if (is_combined) {
      herd_cols <- c(
        "Troupeaux_testes",
        "Troupeaux_resultat_combine_positif",
        "Troupeaux_infectes_resultat_combine_positif",
        "Troupeaux_non_infectes_resultat_combine_positif"
      )
      required_cols <- c("Annee", "Repetition", herd_cols)
      missing_cols <- setdiff(required_cols, names(data))
      if (length(missing_cols) > 0L) {
        stop(
          paste0("Internal plotting error: missing final herd-test column(s): ", paste(missing_cols, collapse = ", "), "."),
          call. = FALSE
        )
      }

      plot_data <- data %>%
        select(Annee, Repetition, all_of(herd_cols)) %>%
        pivot_longer(
          cols = all_of(herd_cols),
          names_to = "Indicateur",
          values_to = "Value"
        ) %>%
        mutate(
          Indicateur = recode(
            Indicateur,
            Troupeaux_testes = "Herds tested",
            Troupeaux_resultat_combine_positif =
              "Herds with a positive strategy result (true-positive + false-positive herds)",
            Troupeaux_infectes_resultat_combine_positif =
              "Infected herds with a positive strategy result",
            Troupeaux_non_infectes_resultat_combine_positif =
              "Non-infected herds with a positive strategy result"
          )
        )

      titre <- "Test 1 + Test 2 strategy result at herd level"
    } else {
      herd_cols <- c(
        "Troupeaux_testes",
        "Troupeaux_resultat_positif",
        "Troupeaux_infectes_resultat_positif",
        "Troupeaux_non_infectes_resultat_positif"
      )
      required_cols <- c("Annee", "Repetition", herd_cols)
      missing_cols <- setdiff(required_cols, names(data))
      if (length(missing_cols) > 0L) {
        stop(
          paste0("Internal plotting error: missing herd-test column(s): ", paste(missing_cols, collapse = ", "), "."),
          call. = FALSE
        )
      }

      plot_data <- data %>%
        select(Annee, Repetition, all_of(herd_cols)) %>%
        pivot_longer(
          cols = all_of(herd_cols),
          names_to = "Indicateur",
          values_to = "Value"
        ) %>%
        mutate(
          Indicateur = recode(
            Indicateur,
            Troupeaux_testes = "Herds tested",
            Troupeaux_resultat_positif =
              "Herds with a positive result (true-positive + false-positive herds)",
            Troupeaux_infectes_resultat_positif =
              "Infected herds with a positive test result",
            Troupeaux_non_infectes_resultat_positif =
              "Non-infected herds with a positive test result"
          )
        )

      titre <- paste0("Test results ", numero_test, " at herd level")
    }

    y_label <- "Number of herds"
  }

  ggplot(
    plot_data,
    aes(x = factor(Annee), y = Value)
  ) +
    geom_boxplot(
      outlier.alpha = 0.65,
      width = 0.70
    ) +
    facet_wrap(
      ~Indicateur,
      scales = "free_y",
      ncol = 2
    ) +
    scale_y_continuous(labels = scales::label_number(big.mark = " ")) +
    labs(
      x = NULL,
      y = y_label,
      title = titre,
      subtitle = if (identical(as.character(numero_test), "final")) {
        "Each boxplot summarizes repetitions separately; the identity positives = TP + FP is checked within each repetition, but medians are not additive."
      } else {
        "Each boxplot shows the distribution across repetitions"
      }
    ) +
    theme_minimal(base_size = 14) +
    theme(
      plot.title = element_text(face = "bold"),
      strip.text = element_text(face = "bold"),
      panel.grid.minor = element_blank(),
      axis.text.x = element_text(angle = 0)
    )
}

cost_stat_label <- function(stat) {
  switch(
    stat,
    median = "Median",
    mean = "Mean",
    iqr = "Median + interquartile range",
    minmax = "Mean + minimum/maximum",
    "Median"
  )
}

format_cost_compact <- function(x, currency_code = "EUR") {
  currency_code <- resolve_currency_code(currency_code)
  vapply(
    as.numeric(x),
    function(z) {
      if (!is.finite(z)) return("—")
      az <- abs(z)
      if (az >= 1e9) {
        paste0(format(round(z / 1e9, 2), trim = TRUE, scientific = FALSE), " B ", currency_code)
      } else if (az >= 1e6) {
        paste0(format(round(z / 1e6, 2), trim = TRUE, scientific = FALSE), " M ", currency_code)
      } else if (az >= 1e3) {
        paste0(format(round(z / 1e3, 2), trim = TRUE, scientific = FALSE), " k ", currency_code)
      } else {
        paste0(format(round(z, 0), big.mark = " ", trim = TRUE, scientific = FALSE), " ", currency_code)
      }
    },
    character(1)
  )
}

make_cost_diagnostic_table <- function(annual_outputs, currency_code = "EUR") {
  currency_code <- resolve_currency_code(currency_code)

  show_bulk <- "bulk_milk_tested_max" %in% names(annual_outputs) &&
    any(coalesce(annual_outputs$bulk_milk_tested_max, 0) > 0, na.rm = TRUE)

  out <- annual_outputs %>%
    transmute(
      currency = currency_code,
      period,
      methode_testing_classique = diagnostic_pathway,
      unites_primaires_classiques_median = serology_primary_test_units_median,
      unites_primaires_classiques_mean = serology_primary_test_units_mean,
      unites_primaires_classiques_min = serology_primary_test_units_min,
      unites_primaires_classiques_p25 = serology_primary_test_units_p25,
      unites_primaires_classiques_p75 = serology_primary_test_units_p75,
      unites_primaires_classiques_max = serology_primary_test_units_max,
      laits_de_tank_analyses_median = bulk_milk_tested_median,
      laits_de_tank_analyses_mean = bulk_milk_tested_mean,
      laits_de_tank_analyses_min = bulk_milk_tested_min,
      laits_de_tank_analyses_p25 = bulk_milk_tested_p25,
      laits_de_tank_analyses_p75 = bulk_milk_tested_p75,
      laits_de_tank_analyses_max = bulk_milk_tested_max,
      nb_bovins_test2_median, nb_bovins_test2_mean, nb_bovins_test2_min,
      nb_bovins_test2_p25, nb_bovins_test2_p75, nb_bovins_test2_max,
      nb_vet_sampling_visits_median, nb_vet_sampling_visits_mean, nb_vet_sampling_visits_min,
      nb_vet_sampling_visits_p25, nb_vet_sampling_visits_p75, nb_vet_sampling_visits_max,
      nb_individual_samples_collected_median, nb_individual_samples_collected_mean, nb_individual_samples_collected_min,
      nb_individual_samples_collected_p25, nb_individual_samples_collected_p75, nb_individual_samples_collected_max,
      cull_herds_diag_only_median, cull_herds_diag_only_mean,
      cull_herds_slaughter_only_median, cull_herds_slaughter_only_mean,
      cull_herds_both_median, cull_herds_both_mean,
      cull_cattle_whole_herd_before_slaughter_exclusion_median,
      cull_cattle_whole_herd_before_slaughter_exclusion_mean,
      cull_cattle_already_slaughtered_excluded_median,
      cull_cattle_already_slaughtered_excluded_mean,
      cull_cattle_reactor_only_median, cull_cattle_reactor_only_mean,
      cull_cattle_slaughter_triggered_payable_median,
      cull_cattle_slaughter_triggered_payable_mean,
      cull_cattle_farm_payable_median,
      cull_cattle_farm_payable_mean,
      nb_bovins_abattus_median, nb_bovins_abattus_mean,
      nb_bovins_abattus_facturables_median, nb_bovins_abattus_facturables_mean,
      cout_testing_classique_median = cost_test1_total_median,
      cout_testing_classique_mean = cost_test1_total_mean,
      cout_testing_classique_min = cost_test1_total_min,
      cout_testing_classique_p25 = cost_test1_total_p25,
      cout_testing_classique_p75 = cost_test1_total_p75,
      cout_testing_classique_max = cost_test1_total_max,
      cout_lait_de_tank_median = cost_bulk_milk_total_median,
      cout_lait_de_tank_mean = cost_bulk_milk_total_mean,
      cout_lait_de_tank_min = cost_bulk_milk_total_min,
      cout_lait_de_tank_p25 = cost_bulk_milk_total_p25,
      cout_lait_de_tank_p75 = cost_bulk_milk_total_p75,
      cout_lait_de_tank_max = cost_bulk_milk_total_max,
      cout_test2_individuel_median = cost_test2_total_median,
      cout_test2_individuel_mean = cost_test2_total_mean,
      cout_test2_individuel_min = cost_test2_total_min,
      cout_test2_individuel_p25 = cost_test2_total_p25,
      cout_test2_individuel_p75 = cost_test2_total_p75,
      cout_test2_individuel_max = cost_test2_total_max,
      cout_deplacements_veterinaires_median = cost_vet_transport_total_median,
      cout_deplacements_veterinaires_mean = cost_vet_transport_total_mean,
      cout_deplacements_veterinaires_min = cost_vet_transport_total_min,
      cout_deplacements_veterinaires_p25 = cost_vet_transport_total_p25,
      cout_deplacements_veterinaires_p75 = cost_vet_transport_total_p75,
      cout_deplacements_veterinaires_max = cost_vet_transport_total_max,
      cout_prises_echantillons_median = cost_sample_collection_total_median,
      cout_prises_echantillons_mean = cost_sample_collection_total_mean,
      cout_prises_echantillons_min = cost_sample_collection_total_min,
      cout_prises_echantillons_p25 = cost_sample_collection_total_p25,
      cout_prises_echantillons_p75 = cost_sample_collection_total_p75,
      cout_prises_echantillons_max = cost_sample_collection_total_max,
      cost_culling_total_median, cost_culling_total_mean,
      cost_culling_slaughterhouse_total_median, cost_culling_slaughterhouse_total_mean,
      cost_culling_farm_total_median, cost_culling_farm_total_mean,
      cost_culling_reactor_only_total_median, cost_culling_reactor_only_total_mean,
      cost_total_median, cost_total_mean, cost_total_min, cost_total_p25,
      cost_total_p75, cost_total_max,
      cost_reconciliation_error_median, cost_reconciliation_error_mean,
      cost_reconciliation_error_min, cost_reconciliation_error_max
    )

  if (!show_bulk) {
    out <- out %>%
      select(
        -starts_with("laits_de_tank_analyses_"),
        -starts_with("cout_lait_de_tank_")
      )
  }

  out
}

make_economic_audit_table <- function(all_summaries, params) {
  currency <- resolve_currency_code(params$currency_code %||% "EUR")
  end <- all_summaries %>% filter(stage == "end")
  if (nrow(end) == 0L) return(tibble::tibble())

  show_bulk <- isTRUE(params$enable_bulk_milk) &&
    any(coalesce(end$bulk_milk_tested, 0L) > 0L, na.rm = TRUE)

  out <- end %>%
    transmute(
      Year = period,
      Repetition = rep_id,
      Currency = currency,
      `Primary conventional test units` = serology_primary_test_units,
      `Primary conventional testing cost` = cost_test1_total,
      `Bulk-milk tests` = bulk_milk_tested,
      `Bulk-milk testing cost` = cost_bulk_milk_total,
      `Individual Test 2 cattle` = nb_bovins_test2,
      `Individual Test 2 cost` = cost_test2_total,
      `Veterinary sampling visits` = nb_vet_sampling_visits,
      `Veterinary travel cost` = cost_vet_transport_total,
      `Individual samples collected` = nb_individual_samples_collected,
      `Sample collection cost` = cost_sample_collection_total,

      `Confirmed herds — on-farm only` = cull_herds_diag_only,
      `Confirmed herds — slaughterhouse only` = cull_herds_slaughter_only,
      `Confirmed herds — both pathways` = cull_herds_both,

      `Cattle charged — slaughterhouse-triggered culling` = cull_cattle_slaughter_triggered_payable,
      `Culling cost — slaughterhouse-triggered` = cost_culling_slaughterhouse_total,
      `Cattle charged — on-farm detection only` = cull_cattle_farm_payable,
      `Culling cost — on-farm detection only` = cost_culling_farm_total,
      `Unconfirmed conventional reactors culled` = cull_cattle_reactor_only,
      `Culling cost — reactor only` = cost_culling_reactor_only_total,

      `Whole-herd culling cattle before routine-slaughter exclusion` = cull_cattle_whole_herd_before_slaughter_exclusion,
      `Already routinely slaughtered cattle excluded from culling cost` = cull_cattle_already_slaughtered_excluded,
      `Cattle charged for surveillance-related culling` = nb_bovins_abattus_facturables,
      `Culling cost — total` = cost_culling_total,

      `Total modelled cost` = cost_total,
      `Cost reconciliation error` = cost_reconciliation_error,

      `Implied Test 1 unit cost` = if_else(
        serology_primary_test_units > 0,
        cost_test1_total / serology_primary_test_units,
        NA_real_
      ),
      `Implied Test 2 unit cost` = if_else(
        nb_bovins_test2 > 0,
        cost_test2_total / nb_bovins_test2,
        NA_real_
      ),
      `Implied veterinary visit cost` = if_else(
        nb_vet_sampling_visits > 0,
        cost_vet_transport_total / nb_vet_sampling_visits,
        NA_real_
      ),
      `Implied sample collection cost` = if_else(
        nb_individual_samples_collected > 0,
        cost_sample_collection_total / nb_individual_samples_collected,
        NA_real_
      ),
      `Implied culling cost per charged animal` = if_else(
        nb_bovins_abattus_facturables > 0,
        cost_culling_total / nb_bovins_abattus_facturables,
        NA_real_
      )
    )

  if (!show_bulk) {
    out <- out %>%
      select(-`Bulk-milk tests`, -`Bulk-milk testing cost`)
  }

  out %>%
    arrange(desc(`Total modelled cost`), Year, Repetition)
}

make_slaughter_diagnostic_table <- function(annual_outputs) {
  annual_outputs %>%
    transmute(
      period,
      slaughter_requested_anim_median, slaughter_requested_anim_mean, slaughter_requested_anim_min, slaughter_requested_anim_p25, slaughter_requested_anim_p75, slaughter_requested_anim_max,
      slaughter_capped_anim_median, slaughter_capped_anim_mean, slaughter_capped_anim_min, slaughter_capped_anim_p25, slaughter_capped_anim_p75, slaughter_capped_anim_max,
      nb_bovins_abattoir_median, nb_bovins_abattoir_mean, nb_bovins_abattoir_min, nb_bovins_abattoir_p25, nb_bovins_abattoir_p75, nb_bovins_abattoir_max,
      infected_slaughter_anim_median, infected_slaughter_anim_mean, infected_slaughter_anim_min, infected_slaughter_anim_p25, infected_slaughter_anim_p75, infected_slaughter_anim_max,
      noninfected_slaughter_anim_median, noninfected_slaughter_anim_mean, noninfected_slaughter_anim_min, noninfected_slaughter_anim_p25, noninfected_slaughter_anim_p75, noninfected_slaughter_anim_max,
      slaughter_TP_anim_median, slaughter_TP_anim_mean, slaughter_TP_anim_min, slaughter_TP_anim_p25, slaughter_TP_anim_p75, slaughter_TP_anim_max,
      slaughter_FN_anim_median, slaughter_FN_anim_mean, slaughter_FN_anim_min, slaughter_FN_anim_p25, slaughter_FN_anim_p75, slaughter_FN_anim_max,
      slaughter_FP_anim_median, slaughter_FP_anim_mean, slaughter_FP_anim_min, slaughter_FP_anim_p25, slaughter_FP_anim_p75, slaughter_FP_anim_max,
      slaughter_TN_anim_median, slaughter_TN_anim_mean, slaughter_TN_anim_min, slaughter_TN_anim_p25, slaughter_TN_anim_p75, slaughter_TN_anim_max,
      slaughter_pos_anim_median, slaughter_pos_anim_mean, slaughter_pos_anim_min, slaughter_pos_anim_p25, slaughter_pos_anim_p75, slaughter_pos_anim_max,
      slaughter_pos_herd_median, slaughter_pos_herd_mean, slaughter_pos_herd_min, slaughter_pos_herd_p25, slaughter_pos_herd_p75, slaughter_pos_herd_max,
      detected_slaughter_herd_median, detected_slaughter_herd_mean, detected_slaughter_herd_min, detected_slaughter_herd_p25, detected_slaughter_herd_p75, detected_slaughter_herd_max,
      slaughter_TP_herd_median, slaughter_TP_herd_mean,
      slaughter_FP_herd_median, slaughter_FP_herd_mean,
      infected_herds_with_slaughter_median, infected_herds_with_slaughter_mean,
      infected_anim_in_herds_with_slaughter_median, infected_anim_in_herds_with_slaughter_mean,
      fraction_infected_herds_detected_median = slaughter_fraction_infected_herds_detected_median,
      fraction_infected_herds_detected_mean = slaughter_fraction_infected_herds_detected_mean,
      fraction_infected_anim_arriving_median = slaughter_fraction_infected_anim_arriving_median,
      fraction_infected_anim_arriving_mean = slaughter_fraction_infected_anim_arriving_mean,
      observed_true_detection_rate_median = slaughter_true_detection_rate_median,
      observed_true_detection_rate_mean = slaughter_true_detection_rate_mean,
      observed_false_positive_rate_median = slaughter_false_positive_rate_median,
      observed_false_positive_rate_mean = slaughter_false_positive_rate_mean,
      observed_specificity_median = slaughter_observed_specificity_median,
      observed_specificity_mean = slaughter_observed_specificity_mean
    )
}

slaughter_stat_label <- cost_stat_label

plot_slaughter_detection <- function(annual_outputs, stat = "median") {
  stat <- match.arg(stat, c("median", "mean", "iqr", "minmax"))
  center <- if (stat %in% c("mean", "minmax")) "mean" else "median"
  low <- if (stat == "iqr") "p25" else if (stat == "minmax") "min" else center
  high <- if (stat == "iqr") "p75" else if (stat == "minmax") "max" else center

  plot_data <- annual_outputs %>%
    transmute(
      period,
      `Cattle used by the slaughterhouse model (after caps)_low` = .data[[paste0("nb_bovins_abattoir_", low)]],
      `Cattle used by the slaughterhouse model (after caps)_mid` = .data[[paste0("nb_bovins_abattoir_", center)]],
      `Cattle used by the slaughterhouse model (after caps)_high` = .data[[paste0("nb_bovins_abattoir_", high)]],
      `Infected cattle arriving at slaughterhouse_low` = .data[[paste0("infected_slaughter_anim_", low)]],
      `Infected cattle arriving at slaughterhouse_mid` = .data[[paste0("infected_slaughter_anim_", center)]],
      `Infected cattle arriving at slaughterhouse_high` = .data[[paste0("infected_slaughter_anim_", high)]],
      `True positives at slaughterhouse_low` = .data[[paste0("slaughter_TP_anim_", low)]],
      `True positives at slaughterhouse_mid` = .data[[paste0("slaughter_TP_anim_", center)]],
      `True positives at slaughterhouse_high` = .data[[paste0("slaughter_TP_anim_", high)]],
      `False positives at slaughterhouse_low` = .data[[paste0("slaughter_FP_anim_", low)]],
      `False positives at slaughterhouse_mid` = .data[[paste0("slaughter_FP_anim_", center)]],
      `False positives at slaughterhouse_high` = .data[[paste0("slaughter_FP_anim_", high)]]
    ) %>%
    pivot_longer(-period, names_to = c("indicateur", ".value"), names_pattern = "(.+)_(low|mid|high)")

  p <- ggplot(plot_data, aes(x = period, y = mid))
  if (stat %in% c("iqr", "minmax")) {
    p <- p + geom_ribbon(aes(ymin = low, ymax = high), alpha = 0.14)
  }
  p +
    geom_line(linewidth = 1.05) +
    geom_point(size = 2.2) +
    facet_wrap(~indicateur, scales = "free_y", ncol = 2) +
    scale_x_continuous(breaks = seq.int(min(plot_data$period), max(plot_data$period), by = 1)) +
    scale_y_continuous(
      breaks = function(limits) {
        limits <- as.numeric(limits)
        if (length(limits) == 2L && all(is.finite(limits))) {
          lo <- floor(max(0, limits[1]))
          hi <- ceiling(max(limits))
          if ((hi - lo) <= 25L) return(seq.int(lo, hi, by = 1L))
        }
        scales::pretty_breaks()(limits)
      },
      labels = scales::label_number(big.mark = " ")
    ) +
    labs(
      x = NULL,
      y = paste0("Number of cattle - ", slaughter_stat_label(stat)),
      title = paste0("Slaughterhouse surveillance - ", slaughter_stat_label(stat)),
      subtitle = if (stat == "iqr") "Absolute counts; each chart has its own vertical scale; for small counts (especially TP), ticks use integer steps of 1; shaded area = P25–P75." else if (stat == "minmax") "Absolute counts; each chart has its own vertical scale; for small counts (especially TP), ticks use integer steps of 1; shaded area = minimum–maximum." else "Absolute counts; each chart has its own vertical scale; for small counts (especially TP), ticks use integer steps of 1."
    ) +
    theme_minimal(base_size = 14) +
    theme(
      plot.title = element_text(face = "bold"),
      strip.text = element_text(face = "bold"),
      panel.grid.minor = element_blank()
    )
}

detection_period <- function(data, period, params, verify_slaughter_reference = FALSE) {
  # Profilage détaillé sans effet sur le flux RNG : proc.time() n'effectue aucun
  # tirage aléatoire. Les temps sont attachés au résultat puis collectés par le moteur.
  detection_timing <- list()
  dti <- 0L
  collect_detection_timing <- !isTRUE(params$optimization_fast_mode) && !identical(params$collect_timing_profile, FALSE)
  dtic <- function() {
    if (collect_detection_timing) unname(proc.time()[["elapsed"]]) else 0
  }
  dadd <- function(phase, started) {
    if (!collect_detection_timing) return(invisible(NULL))
    dti <<- dti + 1L
    detection_timing[[dti]] <<- tibble::tibble(
      phase = as.character(phase),
      period = as.integer(period),
      elapsed_seconds = as.numeric(unname(proc.time()[["elapsed"]]) - started)
    )
  }
  detection_setup_t0 <- dtic()

  serology_method <- as.character(params$diagnostic_pathway %||% "individual")
  if (!(serology_method %in% c("individual", "sample_pool"))) {
    stop("Internal error: conventional testing must be individual or pooled.", call. = FALSE)
  }
  test_strategy <- if (identical(serology_method, "individual")) {
    as.character(params$test_strategy %||% "series")
  } else {
    "series"
  }
  if (!(test_strategy %in% c("series", "parallel"))) {
    stop("Internal error: unknown diagnostic strategy.", call. = FALSE)
  }
  classic_enabled <- classic_testing_enabled(params)

  # Les agrégats d'âge ont déjà été calculés une seule fois au début de l'year
  # (après les mouvements/repeuplements de l'intervalle précédent). Aucun âge ni
  # statut infectieux ne change entre cet état de début d'year et la détection :
  # ne pas recalculer ici toute la démographie.

  n_rows <- nrow(data)
  selected_group_current <- if (classic_enabled) {
    ((as.integer(period) - 1L) %% as.integer(params$group_divisor)) + 1L
  } else {
    NA_integer_
  }
  classic_eligible <- classic_herd_eligible(data, params)

  # L'âge et le statut infectieux sont persistants dans les cohortes; aucune
  # réallocation aléatoire annuelle des infectés n'est réalisée.
  validate_infected_age_snapshot(data)

  rep_levels <- sort(unique(as.integer(data$rep_id)))
  rep_idx <- match(as.integer(data$rep_id), rep_levels)
  n_rep_active <- length(rep_levels)

  # Diagnostic performance is modelled at the annual surveillance-campaign level.
  # For each Monte Carlo repetition and simulated year, one Se and one Sp value are
  # drawn for each relevant diagnostic stage and shared by all corresponding tested
  # units in that repetition-year. A non-deterministic Se/Sp distribution therefore
  # represents genuine between-campaign (year-to-year) variation in effective test
  # performance, not animal-level heterogeneity and not epistemic uncertainty about
  # one fixed Se/Sp value. Independent random sub-streams are used by parameter, so
  # changing the Sp1 distribution does not shift Se2 or the sampled-cattle RNG stream.
  # Years remain distinct because period is part of core_seed().

  # Performances du programme classique et du Individual Test 2. En mode
  # « bulk milk only », aucun paramètre du Test 1/pool n'est tiré :
  # les réglages cachés du testing classique ne peuvent donc pas déplacer le
  # flux RNG du suivi individuel ni influencer les résultats du scénario.
  sensitivityTEST1_year <- rep(NA_real_, n_rep_active)
  specificityTEST1_year <- rep(NA_real_, n_rep_active)
  primary_component <- NA_character_
  primary_age_class <- NA_character_
  if (classic_enabled && identical(serology_method, "individual")) {
    set.seed(core_seed(params$master_seed, 1L, period, 1101L))
    sensitivityTEST1_year <- clip01(draw_distribution(
      n_rep_active, params$sens_test1_dist, params$sens_min_test1,
      params$sens_max_test1, params$sens_central_test1, params$sens_kappa_test1
    ))
    set.seed(core_seed(params$master_seed, 1L, period, 1102L))
    specificityTEST1_year <- clip01(draw_distribution(
      n_rep_active, params$spec_test1_dist, params$spec_min_test1,
      params$spec_max_test1, params$spec_central_test1, params$spec_kappa_test1
    ))
    primary_component <- "Individual Test 1"
    primary_age_class <- "individual"
  } else if (classic_enabled) {
    set.seed(core_seed(params$master_seed, 1L, period, 1111L))
    sensitivityTEST1_year <- clip01(draw_distribution(
      n_rep_active, params$pool_sens_dist, params$pool_sens_min,
      params$pool_sens_max, params$pool_sens_central, params$pool_sens_kappa
    ))
    set.seed(core_seed(params$master_seed, 1L, period, 1112L))
    specificityTEST1_year <- clip01(draw_distribution(
      n_rep_active, params$pool_spec_dist, params$pool_spec_min,
      params$pool_spec_max, params$pool_spec_central, params$pool_spec_kappa
    ))
    primary_component <- "Pooled test"
    primary_age_class <- paste0("sample_pool_max_", as.integer(params$sample_pool_size), "_animals")
  }
  set.seed(core_seed(params$master_seed, 1L, period, 1121L))
  sensitivityTEST2_year <- clip01(draw_distribution(
    n_rep_active, params$sens_test2_dist, params$sens_min_test2,
    params$sens_max_test2, params$sens_central_test2, params$sens_kappa_test2
  ))
  set.seed(core_seed(params$master_seed, 1L, period, 1122L))
  specificityTEST2_year <- clip01(draw_distribution(
    n_rep_active, params$spec_test2_dist, params$spec_min_test2,
    params$spec_max_test2, params$spec_central_test2, params$spec_kappa_test2
  ))

  # Le flux RNG du testing classique n'est sauvegardé que si le lait de tank
  # est réellement actif. Il sera restauré après le sous-flux dédié au tank.
  test_performance_log <- dplyr::bind_rows(
    if (classic_enabled) {
      tibble::tibble(
        period = as.integer(period), rep_id = rep_levels,
        component = primary_component, age_class = primary_age_class,
        sensitivity = as.numeric(sensitivityTEST1_year),
        specificity = as.numeric(specificityTEST1_year)
      )
    } else {
      empty_realized_performance_log()
    },
    tibble::tibble(
      period = as.integer(period), rep_id = rep_levels,
      component = "Individual Test 2", age_class = "individual_followup",
      sensitivity = as.numeric(sensitivityTEST2_year),
      specificity = as.numeric(specificityTEST2_year)
    )
  )

  # Le lait de tank est un programme distinct. Ses performances utilisent un
  # sous-flux propre. En mode combiné, cela évite de déplacer les tirages du
  # programme classique, sauf par l'exclusion intentionnelle des troupeaux tank.
  bulk_milk_sensitivity_year <- rep(NA_real_, n_rep_active)
  bulk_milk_specificity_year <- rep(NA_real_, n_rep_active)
  if (isTRUE(params$enable_bulk_milk)) {
    set.seed(core_seed(params$master_seed, 1L, period, 1131L))
    bulk_milk_sensitivity_year <- clip01(draw_distribution(
      n_rep_active, params$bulk_milk_sens_dist, params$bulk_milk_sens_min,
      params$bulk_milk_sens_max, params$bulk_milk_sens_central, params$bulk_milk_sens_kappa
    ))
    set.seed(core_seed(params$master_seed, 1L, period, 1132L))
    bulk_milk_specificity_year <- clip01(draw_distribution(
      n_rep_active, params$bulk_milk_spec_dist, params$bulk_milk_spec_min,
      params$bulk_milk_spec_max, params$bulk_milk_spec_central, params$bulk_milk_spec_kappa
    ))
    test_performance_log <- dplyr::bind_rows(
      test_performance_log,
      tibble::tibble(
        period = as.integer(period), rep_id = rep_levels,
        component = "Bulk milk", age_class = "bulk_milk_herd_level",
        sensitivity = as.numeric(bulk_milk_sensitivity_year),
        specificity = as.numeric(bulk_milk_specificity_year)
      )
    )
  }

  data$selected_group <- rep.int(as.integer(selected_group_current), n_rows)
  data$selected_by_rotation <- as.logical(
    classic_eligible & !is.na(selected_group_current) & data$group_num == selected_group_current
  )
  data$total_positive_anim <- pmin(as.integer(data$total_positive_anim), as.integer(data$herdsize))
  data$herd_positive <- as.integer(data$total_positive_anim > 0L)
  data$withinherd_prevalence <- ifelse(
    data$herd_positive == 1L & data$total_positive_anim > 0L & data$herdsize > 0L,
    data$total_positive_anim / data$herdsize, 0
  )
  data$sensitivityTEST1_draw <- sensitivityTEST1_year[rep_idx]
  data$specificityTEST1_draw <- specificityTEST1_year[rep_idx]
  data$sensitivityTEST2_draw <- sensitivityTEST2_year[rep_idx]
  data$specificityTEST2_draw <- specificityTEST2_year[rep_idx]
  data$bulk_milk_sensitivity_draw <- bulk_milk_sensitivity_year[rep_idx]
  data$bulk_milk_specificity_draw <- bulk_milk_specificity_year[rep_idx]

  data <- compute_risk_eligibility(data, params)
  data$bulk_milk_selected <- select_bulk_milk_rotation(data, period, params) & data$risk_eligible_herd
  data$selected_for_serology <- as.logical(
    data$selected_by_rotation & data$risk_eligible_herd & !data$bulk_milk_selected
  )
  data$selected_for_test <- as.logical(data$selected_for_serology | data$bulk_milk_selected)

  if (isTRUE(params$enable_risk_filter) &&
      any(data$selected_for_test & !data$risk_eligible_herd, na.rm = TRUE)) {
    stop(
      "Internal error: active surveillance selected a herd that does not meet the risk filter.",
      call. = FALSE
    )
  }

  data$diagnostic_channel <- rep.int("none", n_rows)
  data$diagnostic_channel[data$selected_for_serology] <- if (identical(serology_method, "sample_pool")) {
    "serology_pool"
  } else {
    "serology_individual"
  }
  data$diagnostic_channel[data$bulk_milk_selected] <- "bulk_milk"

  # All diagnostic output columns already carry their clean zero/NA values from
  # the immutable repetition template. Avoid reallocating dozens of vectors here.
  # This function is internal and is only called on core_make_herd_data() output.

  dadd("diagnostic_preparation_and_parameters", detection_setup_t0)

  # -------------------------------------------------------------------
  # PROGRAMME CLASSIQUE — individuel OU pools
  # -------------------------------------------------------------------
  # Diagnostic-outcome RNG is independent of the annual campaign-level Se/Sp draws.
  # Between-campaign diagnostic-performance variation is retained through the Se/Sp
  # values drawn above, while those draws do not arbitrarily change the random
  # composition of the sampled cattle.
  set.seed(core_seed(params$master_seed, 1L, period, 1201L))
  if (classic_enabled && identical(serology_method, "individual")) {
    individual_primary_t0 <- dtic()
    selected_idx <- which(data$selected_for_serology)
    if (length(selected_idx) > 0L) {
      ss <- compute_sample_size(
        data$nb_test_age_eligible[selected_idx], params$test1_sampling_mode,
        params$test1_sample_n, params$test1_sample_percent
      )
      data$sample_size[selected_idx] <- as.integer(ss)
      data$primary_sampled_animals[selected_idx] <- as.integer(ss)
      data$primary_test_units[selected_idx] <- as.integer(ss)
    }
    tested_idx <- which(data$selected_for_serology & data$sample_size > 0L)
    data$diagnostic_tested_herd[tested_idx] <- TRUE

    if (length(tested_idx) > 0L) {
      inf_idx <- tested_idx[data$herd_positive[tested_idx] == 1L & data$positive_anim_eligible[tested_idx] > 0L]
      if (length(inf_idx) > 0L) {
        data$positive_anim[inf_idx] <- rhyper_vec(
          length(inf_idx), data$positive_anim_eligible[inf_idx],
          pmax(0L, data$nb_test_age_eligible[inf_idx] - data$positive_anim_eligible[inf_idx]),
          data$sample_size[inf_idx]
        )
      }
      data$negative_anim[tested_idx] <- data$sample_size[tested_idx] - data$positive_anim[tested_idx]
      tp_idx <- tested_idx[data$positive_anim[tested_idx] > 0L]
      if (length(tp_idx) > 0L) data$test_TP_anim[tp_idx] <- stats::rbinom(length(tp_idx), data$positive_anim[tp_idx], data$sensitivityTEST1_draw[tp_idx])
      data$test_FN_anim[tested_idx] <- data$positive_anim[tested_idx] - data$test_TP_anim[tested_idx]
      data$test_TN_anim[tested_idx] <- stats::rbinom(length(tested_idx), pmax(0L, data$negative_anim[tested_idx]), data$specificityTEST1_draw[tested_idx])
      data$test_FP_anim[tested_idx] <- data$negative_anim[tested_idx] - data$test_TN_anim[tested_idx]
      data$sensitivityTEST1[tested_idx] <- data$sensitivityTEST1_draw[tested_idx]
      data$specificityTEST1[tested_idx] <- data$specificityTEST1_draw[tested_idx]
      data$total_test_pos_anim[tested_idx] <- data$test_TP_anim[tested_idx] + data$test_FP_anim[tested_idx]
      data$primary_positive_units[tested_idx] <- data$total_test_pos_anim[tested_idx]
      data$primary_TP_units[tested_idx] <- data$test_TP_anim[tested_idx]
      data$primary_FP_units[tested_idx] <- data$test_FP_anim[tested_idx]
      data$test_pos_herd[tested_idx] <- as.integer(data$total_test_pos_anim[tested_idx] > 0L)
      data$test_neg_herd[tested_idx] <- as.integer(data$test_pos_herd[tested_idx] == 0L)
      data$test_TP_herd[tested_idx] <- as.integer(data$test_pos_herd[tested_idx] == 1L & data$herd_positive[tested_idx] == 1L)
      data$test_FP_herd[tested_idx] <- as.integer(data$test_pos_herd[tested_idx] == 1L & data$herd_positive[tested_idx] == 0L)
      data$individual_strategy_sensitivity[tested_idx] <- if (identical(test_strategy, "series")) {
        clip01(data$sensitivityTEST1_draw[tested_idx] * data$sensitivityTEST2_draw[tested_idx])
      } else {
        clip01(1 - (1 - data$sensitivityTEST1_draw[tested_idx]) * (1 - data$sensitivityTEST2_draw[tested_idx]))
      }
    }

    hse_idx <- which(data$herd_positive == 1L & data$sample_size > 0L)
    if (length(hse_idx) > 0L) {
      data$expected_hse_herd[hse_idx] <- expected_herd_sensitivity(
        data$nb_test_age_eligible[hse_idx], data$positive_anim_eligible[hse_idx],
        data$sample_size[hse_idx], data$individual_strategy_sensitivity[hse_idx]
      )
    }

    dadd("individual_serology_test1_and_hse", individual_primary_t0)
    test2_t0 <- dtic()
    if (identical(test_strategy, "series")) {
      data$retest_sample_size[tested_idx] <- data$total_test_pos_anim[tested_idx]
      data$retest_true_positive_pool[tested_idx] <- data$test_TP_anim[tested_idx]
      data$retest_false_positive_pool[tested_idx] <- data$test_FP_anim[tested_idx]
      retest_idx <- tested_idx[data$total_test_pos_anim[tested_idx] > 0L]
      if (length(retest_idx) > 0L) {
        data$sensitivityTEST2[retest_idx] <- data$sensitivityTEST2_draw[retest_idx]
        data$specificityTEST2[retest_idx] <- data$specificityTEST2_draw[retest_idx]
        data$sensitivity_RETEST[retest_idx] <- clip01(data$sensitivityTEST1_draw[retest_idx] * data$sensitivityTEST2_draw[retest_idx])
        data$specificity_RETEST[retest_idx] <- clip01(1 - (1 - data$specificityTEST1_draw[retest_idx]) * (1 - data$specificityTEST2_draw[retest_idx]))
        a <- retest_idx[data$retest_true_positive_pool[retest_idx] > 0L]
        if (length(a) > 0L) data$retest_TP_TP_anim[a] <- stats::rbinom(length(a), data$retest_true_positive_pool[a], data$sensitivityTEST2_draw[a])
        b <- retest_idx[data$retest_false_positive_pool[retest_idx] > 0L]
        if (length(b) > 0L) data$retest_FP_FP_anim[b] <- stats::rbinom(length(b), data$retest_false_positive_pool[b], 1 - data$specificityTEST2_draw[b])
      }
      data$retest_TP_FN_anim[tested_idx] <- data$retest_true_positive_pool[tested_idx] - data$retest_TP_TP_anim[tested_idx]
      data$retest_FP_TN_anim[tested_idx] <- data$retest_false_positive_pool[tested_idx] - data$retest_FP_FP_anim[tested_idx]
      data$total_retest_pos_anim[tested_idx] <- data$retest_TP_TP_anim[tested_idx] + data$retest_FP_FP_anim[tested_idx]
      data$retest_trp_pos[tested_idx] <- as.integer(data$total_retest_pos_anim[tested_idx] > 0L)
      data$test2_TP_herd[tested_idx] <- as.integer(data$retest_trp_pos[tested_idx] == 1L & data$herd_positive[tested_idx] == 1L)
      data$test2_FP_herd[tested_idx] <- as.integer(data$retest_trp_pos[tested_idx] == 1L & data$herd_positive[tested_idx] == 0L)
      data$final_diag_TP_anim[tested_idx] <- data$retest_TP_TP_anim[tested_idx]
      data$final_diag_FP_anim[tested_idx] <- data$retest_FP_FP_anim[tested_idx]
    } else {
      data$retest_sample_size[tested_idx] <- data$sample_size[tested_idx]
      data$retest_true_positive_pool[tested_idx] <- data$positive_anim[tested_idx]
      data$retest_false_positive_pool[tested_idx] <- data$negative_anim[tested_idx]
      data$sensitivityTEST2[tested_idx] <- data$sensitivityTEST2_draw[tested_idx]
      data$specificityTEST2[tested_idx] <- data$specificityTEST2_draw[tested_idx]
      data$sensitivity_RETEST[tested_idx] <- clip01(1 - (1 - data$sensitivityTEST1_draw[tested_idx]) * (1 - data$sensitivityTEST2_draw[tested_idx]))
      data$specificity_RETEST[tested_idx] <- clip01(data$specificityTEST1_draw[tested_idx] * data$specificityTEST2_draw[tested_idx])
      if (length(tested_idx) > 0L) {
        x1 <- stats::rbinom(length(tested_idx), pmax(0L, data$test_TP_anim[tested_idx]), data$sensitivityTEST2_draw[tested_idx])
        x2 <- stats::rbinom(length(tested_idx), pmax(0L, data$test_FN_anim[tested_idx]), data$sensitivityTEST2_draw[tested_idx])
        x3 <- stats::rbinom(length(tested_idx), pmax(0L, data$test_FP_anim[tested_idx]), 1 - data$specificityTEST2_draw[tested_idx])
        x4 <- stats::rbinom(length(tested_idx), pmax(0L, data$test_TN_anim[tested_idx]), 1 - data$specificityTEST2_draw[tested_idx])
        data$retest_TP_TP_anim[tested_idx] <- x1 + x2
        data$retest_TP_FN_anim[tested_idx] <- data$retest_true_positive_pool[tested_idx] - data$retest_TP_TP_anim[tested_idx]
        data$retest_FP_FP_anim[tested_idx] <- x3 + x4
        data$retest_FP_TN_anim[tested_idx] <- data$retest_false_positive_pool[tested_idx] - data$retest_FP_FP_anim[tested_idx]
        data$total_retest_pos_anim[tested_idx] <- data$retest_TP_TP_anim[tested_idx] + data$retest_FP_FP_anim[tested_idx]
        data$retest_trp_pos[tested_idx] <- as.integer(data$total_retest_pos_anim[tested_idx] > 0L)
        data$test2_TP_herd[tested_idx] <- as.integer(data$retest_trp_pos[tested_idx] == 1L & data$herd_positive[tested_idx] == 1L)
        data$test2_FP_herd[tested_idx] <- as.integer(data$retest_trp_pos[tested_idx] == 1L & data$herd_positive[tested_idx] == 0L)
        data$final_diag_TP_anim[tested_idx] <- as.integer(data$test_TP_anim[tested_idx] + data$retest_TP_TP_anim[tested_idx] - x1)
        data$final_diag_FP_anim[tested_idx] <- as.integer(data$test_FP_anim[tested_idx] + data$retest_FP_FP_anim[tested_idx] - x3)
      }
    }
    dadd("individual_test2_followup", test2_t0)
  } else if (classic_enabled) {
    pool_primary_t0 <- dtic()
    selected_idx <- which(data$selected_for_serology)
    if (length(selected_idx) > 0L) {
      ss <- compute_sample_size(
        data$nb_test_age_eligible[selected_idx], params$test1_sampling_mode,
        params$test1_sample_n, params$test1_sample_percent
      )
      data$sample_size[selected_idx] <- as.integer(ss)
      data$primary_sampled_animals[selected_idx] <- as.integer(ss)
    }
    tested_idx <- which(data$selected_for_serology & data$sample_size > 0L)
    data$diagnostic_tested_herd[tested_idx] <- TRUE
    if (length(tested_idx) > 0L) {
      inf_idx <- tested_idx[data$herd_positive[tested_idx] == 1L & data$positive_anim_eligible[tested_idx] > 0L]
      if (length(inf_idx) > 0L) {
        data$positive_anim[inf_idx] <- rhyper_vec(
          length(inf_idx), data$positive_anim_eligible[inf_idx],
          pmax(0L, data$nb_test_age_eligible[inf_idx] - data$positive_anim_eligible[inf_idx]),
          data$sample_size[inf_idx]
        )
      }
      data$negative_anim[tested_idx] <- data$sample_size[tested_idx] - data$positive_anim[tested_idx]

      pool_state <- simulate_sample_pool_screening(
        sample_size = data$sample_size[tested_idx],
        infected_sampled = data$positive_anim[tested_idx],
        pool_size = params$sample_pool_size,
        sensitivity_pool = data$sensitivityTEST1_draw[tested_idx],
        specificity_pool = data$specificityTEST1_draw[tested_idx]
      )
      for (nm in names(pool_state)) data[[nm]][tested_idx] <- pool_state[[nm]]

      data$primary_test_units[tested_idx] <- data$pool_n[tested_idx]
      data$primary_positive_units[tested_idx] <- data$pool_positive_n[tested_idx]
      data$primary_TP_units[tested_idx] <- data$pool_true_positive_n[tested_idx]
      data$primary_FP_units[tested_idx] <- data$pool_false_positive_n[tested_idx]
      data$sensitivityTEST1[tested_idx] <- data$sensitivityTEST1_draw[tested_idx]
      data$specificityTEST1[tested_idx] <- data$specificityTEST1_draw[tested_idx]
      data$test_pos_herd[tested_idx] <- as.integer(data$pool_positive_n[tested_idx] > 0L)
      data$test_neg_herd[tested_idx] <- as.integer(data$test_pos_herd[tested_idx] == 0L)
      data$test_TP_herd[tested_idx] <- as.integer(data$test_pos_herd[tested_idx] == 1L & data$herd_positive[tested_idx] == 1L)
      data$test_FP_herd[tested_idx] <- as.integer(data$test_pos_herd[tested_idx] == 1L & data$herd_positive[tested_idx] == 0L)
      data$retest_sample_size[tested_idx] <- data$animals_in_positive_pools[tested_idx]
      data$retest_true_positive_pool[tested_idx] <- data$infected_in_positive_pools[tested_idx]
      data$retest_false_positive_pool[tested_idx] <- data$noninfected_in_positive_pools[tested_idx]
    }

    dadd("pool_creation_and_testing", pool_primary_t0)
    test2_t0 <- dtic()
    retest_idx <- tested_idx[data$animals_in_positive_pools[tested_idx] > 0L]
    if (length(retest_idx) > 0L) {
      data$sensitivityTEST2[retest_idx] <- data$sensitivityTEST2_draw[retest_idx]
      data$specificityTEST2[retest_idx] <- data$specificityTEST2_draw[retest_idx]
      a <- retest_idx[data$retest_true_positive_pool[retest_idx] > 0L]
      if (length(a) > 0L) data$retest_TP_TP_anim[a] <- stats::rbinom(length(a), data$retest_true_positive_pool[a], data$sensitivityTEST2_draw[a])
      b <- retest_idx[data$retest_false_positive_pool[retest_idx] > 0L]
      if (length(b) > 0L) data$retest_FP_FP_anim[b] <- stats::rbinom(length(b), data$retest_false_positive_pool[b], 1 - data$specificityTEST2_draw[b])
    }
    if (length(tested_idx) > 0L) {
      data$retest_TP_FN_anim[tested_idx] <- data$retest_true_positive_pool[tested_idx] - data$retest_TP_TP_anim[tested_idx]
      data$retest_FP_TN_anim[tested_idx] <- data$retest_false_positive_pool[tested_idx] - data$retest_FP_FP_anim[tested_idx]
      data$total_retest_pos_anim[tested_idx] <- data$retest_TP_TP_anim[tested_idx] + data$retest_FP_FP_anim[tested_idx]
      data$retest_trp_pos[tested_idx] <- as.integer(data$total_retest_pos_anim[tested_idx] > 0L)
      data$test2_TP_herd[tested_idx] <- as.integer(data$retest_trp_pos[tested_idx] == 1L & data$herd_positive[tested_idx] == 1L)
      data$test2_FP_herd[tested_idx] <- as.integer(data$retest_trp_pos[tested_idx] == 1L & data$herd_positive[tested_idx] == 0L)
      data$final_diag_TP_anim[tested_idx] <- data$retest_TP_TP_anim[tested_idx]
      data$final_diag_FP_anim[tested_idx] <- data$retest_FP_FP_anim[tested_idx]
    }

    dadd("test2_followup_after_positive_pools", test2_t0)
    pool_hse_t0 <- dtic()
    pool_hse_idx <- which(data$herd_positive == 1L & data$sample_size > 0L)
    if (length(pool_hse_idx) > 0L) {
      data$expected_hse_herd[pool_hse_idx] <- expected_herd_sensitivity_pool(
        eligible_population = data$nb_test_age_eligible[pool_hse_idx],
        infected_eligible = data$positive_anim_eligible[pool_hse_idx],
        sample_size = data$sample_size[pool_hse_idx],
        pool_size = params$sample_pool_size,
        pool_sensitivity = data$sensitivityTEST1_draw[pool_hse_idx],
        followup_sensitivity = data$sensitivityTEST2_draw[pool_hse_idx]
      )
    }
    dadd("analytical_pool_hse", pool_hse_t0)
  }

  # Conserver séparément les unités du programme classique avant de compléter
  # les lignes éventuellement attribuées au programme lait de tank.
  ser_idx <- which(data$selected_for_serology)
  data$serology_primary_test_units <- rep.int(0L, n_rows)
  data$serology_primary_positive_units <- rep.int(0L, n_rows)
  data$serology_primary_TP_units <- rep.int(0L, n_rows)
  data$serology_primary_FP_units <- rep.int(0L, n_rows)
  if (length(ser_idx) > 0L) {
    data$serology_primary_test_units[ser_idx] <- as.integer(data$primary_test_units[ser_idx])
    data$serology_primary_positive_units[ser_idx] <- as.integer(data$primary_positive_units[ser_idx])
    data$serology_primary_TP_units[ser_idx] <- as.integer(data$primary_TP_units[ser_idx])
    data$serology_primary_FP_units[ser_idx] <- as.integer(data$primary_FP_units[ser_idx])
  }

  # -------------------------------------------------------------------
  # PROGRAMME DISTINCT — lait de tank
  # -------------------------------------------------------------------
  if (isTRUE(params$enable_bulk_milk) && any(data$bulk_milk_selected)) {
    bulk_t0 <- dtic()
    # Le résultat de tank et le suivi individuel utilisent un sous-flux distinct.
    set.seed(core_seed(params$master_seed, 1L, period, 1401L))
    tank_idx <- as.logical(data$bulk_milk_selected)
    tank_rows <- which(tank_idx)
    planned <- integer(n_rows)
    planned[tank_rows] <- as.integer(compute_sample_size(
      data$nb_test_age_eligible[tank_rows],
      params$bulk_followup_sampling_mode,
      params$bulk_followup_sample_n,
      params$bulk_followup_sample_percent
    ))

    tank_prob <- ifelse(
      data$herd_positive[tank_rows] == 1L,
      data$bulk_milk_sensitivity_draw[tank_rows],
      1 - data$bulk_milk_specificity_draw[tank_rows]
    )
    tank_positive <- integer(n_rows)
    tank_positive[tank_rows] <- as.integer(
      stats::rbinom(length(tank_rows), size = 1L, prob = tank_prob)
    )

    followup_n <- integer(n_rows)
    positive_tank_rows <- tank_rows[tank_positive[tank_rows] == 1L]
    if (length(positive_tank_rows) > 0L) {
      followup_n[positive_tank_rows] <- planned[positive_tank_rows]
    }

    followup_inf <- integer(n_rows)
    inf_follow_rows <- positive_tank_rows[
      data$herd_positive[positive_tank_rows] == 1L &
        followup_n[positive_tank_rows] > 0L
    ]
    if (length(inf_follow_rows) > 0L) {
      followup_inf[inf_follow_rows] <- rhyper_vec(
        length(inf_follow_rows),
        data$positive_anim_eligible[inf_follow_rows],
        pmax(0L, data$nb_test_age_eligible[inf_follow_rows] -
                    data$positive_anim_eligible[inf_follow_rows]),
        as.integer(followup_n[inf_follow_rows])
      )
    }
    followup_non <- as.integer(followup_n - followup_inf)
    followup_hse <- numeric(n_rows)
    tank_hse_idx <- tank_rows[
      data$herd_positive[tank_rows] == 1L & planned[tank_rows] > 0L
    ]
    if (length(tank_hse_idx) > 0L) {
      followup_hse[tank_hse_idx] <- expected_herd_sensitivity(
        eligible_population = data$nb_test_age_eligible[tank_hse_idx],
        infected_eligible = data$positive_anim_eligible[tank_hse_idx],
        sample_size = planned[tank_hse_idx],
        individual_sensitivity = data$sensitivityTEST2_draw[tank_hse_idx]
      )
      bad_hse <- tank_hse_idx[!is.finite(followup_hse[tank_hse_idx])]
      if (length(bad_hse) > 0L) followup_hse[bad_hse] <- 0
    }

    data$planned_followup_sample_size[tank_idx] <- as.integer(planned[tank_idx])
    data$diagnostic_tested_herd[tank_idx] <- TRUE
    data$primary_sampled_animals[tank_idx] <- 0L
    data$primary_test_units[tank_idx] <- 1L
    data$bulk_milk_tested[tank_idx] <- 1L
    data$bulk_milk_positive[tank_idx] <- tank_positive[tank_idx]
    data$bulk_milk_TP_herd[tank_idx] <- as.integer(tank_positive[tank_idx] == 1L & data$herd_positive[tank_idx] == 1L)
    data$bulk_milk_FP_herd[tank_idx] <- as.integer(tank_positive[tank_idx] == 1L & data$herd_positive[tank_idx] == 0L)
    data$primary_positive_units[tank_idx] <- data$bulk_milk_positive[tank_idx]
    data$primary_TP_units[tank_idx] <- data$bulk_milk_TP_herd[tank_idx]
    data$primary_FP_units[tank_idx] <- data$bulk_milk_FP_herd[tank_idx]
    data$sensitivityTEST1[tank_idx] <- data$bulk_milk_sensitivity_draw[tank_idx]
    data$specificityTEST1[tank_idx] <- data$bulk_milk_specificity_draw[tank_idx]
    data$test_pos_herd[tank_idx] <- data$bulk_milk_positive[tank_idx]
    data$test_neg_herd[tank_idx] <- as.integer(data$bulk_milk_positive[tank_idx] == 0L)
    data$test_TP_herd[tank_idx] <- data$bulk_milk_TP_herd[tank_idx]
    data$test_FP_herd[tank_idx] <- data$bulk_milk_FP_herd[tank_idx]
    data$positive_anim[tank_idx] <- as.integer(followup_inf[tank_idx])
    data$negative_anim[tank_idx] <- as.integer(followup_non[tank_idx])
    data$retest_sample_size[tank_idx] <- as.integer(followup_n[tank_idx])
    data$retest_true_positive_pool[tank_idx] <- as.integer(followup_inf[tank_idx])
    data$retest_false_positive_pool[tank_idx] <- as.integer(followup_non[tank_idx])
    data$sensitivityTEST2[tank_idx] <- ifelse(followup_n[tank_idx] > 0L, data$sensitivityTEST2_draw[tank_idx], NA_real_)
    data$specificityTEST2[tank_idx] <- ifelse(followup_n[tank_idx] > 0L, data$specificityTEST2_draw[tank_idx], NA_real_)
    data$individual_strategy_sensitivity[tank_idx] <- NA_real_
    data$expected_hse_herd[tank_idx] <- ifelse(
      data$herd_positive[tank_idx] == 1L,
      clip01(data$bulk_milk_sensitivity_draw[tank_idx] * followup_hse[tank_idx]),
      NA_real_
    )
    follow_rows <- tank_rows[data$retest_sample_size[tank_rows] > 0L]
    if (length(follow_rows) > 0L) {
      tp_follow <- follow_rows[data$retest_true_positive_pool[follow_rows] > 0L]
      if (length(tp_follow) > 0L) {
        data$retest_TP_TP_anim[tp_follow] <- stats::rbinom(
          length(tp_follow),
          size = pmax(0L, data$retest_true_positive_pool[tp_follow]),
          prob = data$sensitivityTEST2_draw[tp_follow]
        )
      }
      fp_follow <- follow_rows[data$retest_false_positive_pool[follow_rows] > 0L]
      if (length(fp_follow) > 0L) {
        data$retest_FP_FP_anim[fp_follow] <- stats::rbinom(
          length(fp_follow),
          size = pmax(0L, data$retest_false_positive_pool[fp_follow]),
          prob = 1 - data$specificityTEST2_draw[fp_follow]
        )
      }
    }
    data$retest_TP_FN_anim[tank_idx] <- data$retest_true_positive_pool[tank_idx] - data$retest_TP_TP_anim[tank_idx]
    data$retest_FP_TN_anim[tank_idx] <- data$retest_false_positive_pool[tank_idx] - data$retest_FP_FP_anim[tank_idx]
    data$total_retest_pos_anim[tank_idx] <- data$retest_TP_TP_anim[tank_idx] + data$retest_FP_FP_anim[tank_idx]
    data$retest_trp_pos[tank_idx] <- as.integer(data$total_retest_pos_anim[tank_idx] > 0L)
    data$test2_TP_herd[tank_idx] <- as.integer(data$retest_trp_pos[tank_idx] == 1L & data$herd_positive[tank_idx] == 1L)
    data$test2_FP_herd[tank_idx] <- as.integer(data$retest_trp_pos[tank_idx] == 1L & data$herd_positive[tank_idx] == 0L)
    data$final_diag_TP_anim[tank_idx] <- data$retest_TP_TP_anim[tank_idx]
    data$final_diag_FP_anim[tank_idx] <- data$retest_FP_FP_anim[tank_idx]
    dadd("bulk_milk_and_test2_followup", bulk_t0)
  }

  # Résultat individuel final et confirmation parfaite, commun aux programmes.
  diagnostic_finalize_t0 <- dtic()
  data$final_diag_pos_anim <- as.integer(data$final_diag_TP_anim + data$final_diag_FP_anim)
  data$final_diag_pos_herd <- as.integer(data$final_diag_pos_anim > 0L)
  data$final_diag_TP_herd <- as.integer(
    data$final_diag_pos_herd == 1L & data$herd_positive == 1L
  )
  data$final_diag_FP_herd <- as.integer(
    data$final_diag_pos_herd == 1L & data$herd_positive == 0L
  )
  data$final_diag_true_detection_herd <- as.integer(data$final_diag_TP_anim > 0L)
  data$retest_trp_TP_TP <- as.integer(data$final_diag_true_detection_herd)
  data$n_kill_anim_herd <- rep.int(NA_integer_, n_rows)
  kill_herd_idx <- which(data$retest_trp_TP_TP == 1L)
  if (length(kill_herd_idx) > 0L) {
    data$n_kill_anim_herd[kill_herd_idx] <- as.integer(data$herdsize[kill_herd_idx])
  }
  data$n_kill_reactors_unconfirmed <- rep.int(NA_integer_, n_rows)
  reactor_idx <- which(
    data$final_diag_true_detection_herd == 0L & data$final_diag_pos_anim > 0L
  )
  if (length(reactor_idx) > 0L) {
    data$n_kill_reactors_unconfirmed[reactor_idx] <- as.integer(
      data$final_diag_pos_anim[reactor_idx]
    )
  }
  data$total_kill_for_new_monitoring <- rep.int(0L, n_rows)
  if (length(kill_herd_idx) > 0L) {
    data$total_kill_for_new_monitoring[kill_herd_idx] <- data$n_kill_anim_herd[kill_herd_idx]
  }
  reactor_only <- which(
    is.na(data$n_kill_anim_herd) & !is.na(data$n_kill_reactors_unconfirmed)
  )
  if (length(reactor_only) > 0L) {
    data$total_kill_for_new_monitoring[reactor_only] <-
      data$n_kill_reactors_unconfirmed[reactor_only]
  }

  # Temporary diagnostic-draw columns are intentionally left on this ephemeral
  # end-of-year working table. No public summary/export includes them, and the next
  # year is rebuilt from the clean template. Avoiding a full dplyr::select() copy
  # here materially reduces allocation on large herd populations.

  dadd("diagnostic_finalization_and_confirmation", diagnostic_finalize_t0)

  slaughter_t0 <- dtic()
  out <- apply_slaughter_surveillance_verified(
    data, period, params,
    verify_reference = isTRUE(verify_slaughter_reference)
  )
  dadd("slaughterhouse_surveillance", slaughter_t0)
  slaughter_performance_log <- attr(out, "slaughter_performance_log")
  attr(out, "slaughter_performance_log") <- NULL
  if (is.null(slaughter_performance_log)) slaughter_performance_log <- empty_realized_performance_log()
  attr(out, "realized_performance_log") <- dplyr::bind_rows(
    test_performance_log, slaughter_performance_log
  )
  attr(out, "detection_timing_profile") <- if (length(detection_timing) > 0L) {
    dplyr::bind_rows(detection_timing)
  } else {
    tibble::tibble(
      phase = character(0), period = integer(0), elapsed_seconds = numeric(0)
    )
  }
  out
}

draw_withinherd_si_growth <- function(infected, herdsize, growth) {
  infected <- pmax(0L, pmin(as.integer(infected), as.integer(herdsize)))
  herdsize <- pmax(0L, as.integer(herdsize))
  growth <- clip01(as.numeric(growth))
  susceptible <- pmax(0L, herdsize - infected)

  # Le paramètre de croissance g est interprété comme le nombre moyen attendu
  # de nouvelles infections par infecté et par an. Ainsi E[new] = I * g,
  # dans la limite du nombre de susceptibles disponibles. Le tirage binomial
  # évite l'artefact de round(I * (1 + g)) pour les petits nombres d'infectés.
  expected_new <- pmin(as.numeric(susceptible), as.numeric(infected) * growth)
  infection_probability <- ifelse(
    susceptible > 0L,
    pmin(1, expected_new / susceptible),
    0
  )
  new_infections <- stats::rbinom(
    length(infected),
    size = susceptible,
    prob = infection_probability
  )

  tibble::tibble(
    target_total = as.integer(infected + new_infections),
    new_infections = as.integer(new_infections),
    expected_new = as.numeric(expected_new),
    infection_probability = as.numeric(infection_probability)
  )
}








# Nombre d'infectés exportés dans un volume annuel de mouvements.
# n_animals peut dépasser herdsize : le fichier ne comporte qu'une year, donc
# le volume est traité comme une succession de sorties au cours de l'year.
# Après chaque sortie, le troupeau est immédiatement complété par un susceptible,
# ce qui maintient N constant. Une sortie saine ne change pas l'état; lorsqu'un
# infecté est sélectionné, I diminue de 1 et cet infecté ne peut plus ressortir.
#
# Le calcul par temps d'attente géométriques est EXACT pour ce processus et son
# coût est O(nombre d'infectés exportés), pas O(n_animals). Il reste donc rapide
# même pour des flux annuels très supérieurs à la herd size.
draw_infected_exports_from_volume <- function(herdsize, infected, movement_volume) {
  N <- suppressWarnings(as.integer(herdsize))
  I <- suppressWarnings(as.integer(infected))
  K <- suppressWarnings(as.numeric(movement_volume))
  if (length(N) != 1L || length(I) != 1L || length(K) != 1L ||
      is.na(N) || is.na(I) || !is.finite(K) || N <= 0L || I <= 0L || K <= 0) {
    return(0L)
  }
  I <- min(max(0L, I), N)
  K <- floor(K)
  if (I <= 0L || K <= 0) return(0L)

  moved <- 0L
  remaining_slots <- K
  infected_remaining <- I
  while (infected_remaining > 0L && remaining_slots >= 1) {
    p <- infected_remaining / N
    failures <- stats::rgeom(1L, prob = p)
    if (!is.finite(failures)) break
    slots_to_next_infected <- as.numeric(failures) + 1
    if (slots_to_next_infected > remaining_slots) break
    moved <- moved + 1L
    infected_remaining <- infected_remaining - 1L
    remaining_slots <- remaining_slots - slots_to_next_infected
  }
  as.integer(moved)
}


allocate_exports_to_routes <- function(route_volumes, n_exports) {
  v <- as.numeric(route_volumes)
  if (length(v) == 0L) return(integer(0))
  if (any(!is.finite(v) | v < 0 | abs(v - round(v)) > 1e-9)) {
    stop("Internal movement error: route volumes are non-integer or invalid.", call. = FALSE)
  }
  m <- as.integer(n_exports)
  total <- sum(v)
  if (m <= 0L || total <= 0) return(integer(length(v)))
  if (m > total) stop("Internal movement error: more infected cattle exported than movement opportunities.", call. = FALSE)

  out <- integer(length(v))
  remaining_m <- m
  remaining_total <- total
  for (j in seq_along(v)) {
    if (remaining_m <= 0L) break
    if (j == length(v)) {
      if (remaining_m > v[j]) stop("Internal movement error: insufficient capacity on the final route.", call. = FALSE)
      out[j] <- remaining_m
    } else if (v[j] > 0) {
      out[j] <- as.integer(stats::rhyper(
        1L, m = v[j], n = remaining_total - v[j], k = remaining_m
      ))
    }
    remaining_m <- remaining_m - out[j]
    remaining_total <- remaining_total - v[j]
  }
  if (sum(out) != m) stop("Internal movement error: export allocation across routes is inconsistent.", call. = FALSE)
  out
}






make_slaughter_file_match_metrics <- function(tub, slaughter_raw) {
  if (is.null(slaughter_raw) || nrow(slaughter_raw) == 0) {
    return(tibble(
      n_slaughter_file_rows = 0L,
      n_slaughter_rows_missing_herd_id = 0L,
      n_slaughter_unique_herds = 0L,
      n_slaughter_unique_years = 0L,
      n_slaughter_unique_herd_years = 0L,
      n_slaughter_duplicate_herd_year_rows = 0L,
      n_slaughter_herds_matched_model_population = 0L,
      n_slaughter_herds_not_in_model_population = 0L
    ))
  }

  check_required_columns(slaughter_raw, c("herd_id", "year"), "slaughterhouse file")
  herd_id <- stringr::str_trim(as.character(slaughter_raw[["herd_id"]]))
  year <- as.character(slaughter_raw[["year"]])
  missing_id <- is.na(herd_id) | herd_id == ""
  valid <- !missing_id & !is.na(year) & nzchar(year)
  unique_ids <- unique(herd_id[!missing_id])
  matched <- unique_ids[unique_ids %in% tub$farmid]
  herd_year_key <- paste(herd_id[valid], year[valid], sep = "\r")

  tibble(
    n_slaughter_file_rows = nrow(slaughter_raw),
    n_slaughter_rows_missing_herd_id = sum(missing_id),
    n_slaughter_unique_herds = length(unique_ids),
    n_slaughter_unique_years = length(unique(year[valid])),
    n_slaughter_unique_herd_years = length(unique(herd_year_key)),
    n_slaughter_duplicate_herd_year_rows = sum(duplicated(herd_year_key)),
    n_slaughter_herds_matched_model_population = length(matched),
    n_slaughter_herds_not_in_model_population = length(unique_ids) - length(matched)
  )
}


make_internal_checks_table <- function(all_summaries) {
  end <- all_summaries %>% filter(stage == "end")

  tibble(
    controle = c(
      "Test 1 animals: positives = TP + FP",
      "Test 1 herds: positives = TP + FP",
      "Test 2 animals: positives = TP + FP",
      "Test 2 herds: positives = TP + FP",
      "Primary step: positive units = TP + FP",
      "Diagnostic selection: total selected = conventional testing + bulk milk",
      "Effective surveillance: total tested = conventionally tested + bulk-milk samples tested",
      "Primary step: units tested = conventional units + bulk-milk samples tested",
      "Pooled testing: primary serological tests = pools tested",
      "Pooled testing: cattle in positive pools <= total individual Test 2",
      "Annual proportion of dairy herds in the rotation: selected herds = bulk-milk samples tested",
      "Annual proportion of dairy herds in the rotation: positive bulk-milk samples <= samples tested",
      "Costs: total testing = conventional testing + bulk milk + Test 2",
      "Costs: total cost = testing + sampling/travel + cattle culled",
      "Final animal diagnostic result: positives = TP + FP",
      "Final herd diagnostic result: positives = TP + FP",
      "Final herd diagnostic result: confirmed infections <= infected herds with a positive final result",
      "Expected HSe: expected number detected <= infected herds tested",
      "Expected HSe: defined if and only if the denominator is > 0",
      "Expected HSe: ratio is consistent with sum of probabilities / denominator",
      "Simulated HSe: numerator <= infected herds tested",
      "Simulated HSe: defined if and only if the denominator is > 0",
      "Simulated HSe: ratio is consistent with numerator/denominator",
      "Positivity before confirmation: numerator <= infected herds tested",
      "Positivity before confirmation: ratio is consistent with numerator/denominator",
      "Population-level diagnostic-scenario HSe: bounded and defined when infected herds are present",
      "Population-level slaughterhouse HSe: bounded and defined when infected herds are present",
      "Whole-programme HSe: bounded and defined when infected herds are present",
      "Whole-programme HSe >= diagnostic-scenario HSe and slaughterhouse HSe",
      "Simulated whole-programme HSe = union without double counting",
      "Slaughterhouse: total = infected + non-infected",
      "Slaughterhouse: infected = TP + FN",
      "Slaughterhouse: non-infected = TN + FP",
      "Slaughterhouse: positive animals = TP + FP",
      "Slaughterhouse: positive herds = TP + FP",
      "Sampling operations: individual samples collected >= primary sampled animals",
      "Sampling operations: individual samples collected <= primary sampled animals + Test 2 cattle",
      "Conditional realized serology HSe is within [0,1] when defined",
      "Conditional realized bulk-milk HSe is within [0,1] when defined",
      "Economic culling: payable cattle = whole-herd cattle - slaughter exclusion + reactor-only cattle",
      "Economic culling: payable cattle = slaughterhouse-triggered + on-farm-only + reactor-only cattle",
      "Economic culling: routine-slaughter exclusion <= whole-herd cattle",
      "Costs: culling total = slaughterhouse-triggered + on-farm-only + reactor-only",
      "Costs: reconciliation error = 0"
    ),
    n_ecarts = c(
      sum(end$test1_pos_anim != end$test1_TP_anim + end$test1_FP_anim, na.rm = TRUE),
      sum(end$test1_pos_herd != end$test1_TP_herd + end$test1_FP_herd, na.rm = TRUE),
      sum(end$test2_pos_anim != end$test2_TP_anim + end$test2_FP_anim, na.rm = TRUE),
      sum(end$test2_pos_herd != end$test2_TP_herd + end$test2_FP_herd, na.rm = TRUE),
      sum(end$primary_positive_units != end$primary_TP_units + end$primary_FP_units, na.rm = TRUE),
      sum(end$nb_herds_selected != end$nb_serology_herds_selected + end$nb_bulk_milk_herds_selected, na.rm = TRUE),
      sum(end$nb_herds_tested != end$nb_serology_herds_tested + end$bulk_milk_tested, na.rm = TRUE),
      sum(end$primary_test_units != end$serology_primary_test_units + end$bulk_milk_tested, na.rm = TRUE),
      sum(end$diagnostic_pathway == "sample_pool" & end$serology_primary_test_units != end$pool_n, na.rm = TRUE),
      sum(end$diagnostic_pathway == "sample_pool" & end$animals_in_positive_pools > end$nb_bovins_test2, na.rm = TRUE),
      sum(end$nb_bulk_milk_herds_selected != end$bulk_milk_tested, na.rm = TRUE),
      sum(end$bulk_milk_positive > end$bulk_milk_tested, na.rm = TRUE),
      sum(abs(end$cost_testing_total - (end$cost_test1_total + end$cost_bulk_milk_total + end$cost_test2_total)) > 1e-10, na.rm = TRUE),
      sum(abs(end$cost_total - (end$cost_testing_total + end$cost_sampling_operations_total + end$cost_bovins_abattus_total)) > 1e-10, na.rm = TRUE),
      sum(end$final_diag_pos_anim != end$final_diag_TP_anim + end$final_diag_FP_anim, na.rm = TRUE),
      sum(end$final_diag_pos_herd != end$final_diag_TP_herd + end$final_diag_FP_herd, na.rm = TRUE),
      sum(end$final_diag_true_detection_herd > end$final_diag_TP_herd, na.rm = TRUE),
      sum(end$expected_detected_infected_herds > end$nb_infected_herds_tested + 1e-12, na.rm = TRUE),
      sum(
        (end$nb_infected_herds_tested > 0L & !is.finite(end$herd_sensitivity_expected)) |
          (end$nb_infected_herds_tested == 0L & !is.na(end$herd_sensitivity_expected)),
        na.rm = TRUE
      ),
      sum(
        end$nb_infected_herds_tested > 0L &
          abs(end$herd_sensitivity_expected -
                end$expected_detected_infected_herds / end$nb_infected_herds_tested) > 1e-12,
        na.rm = TRUE
      ),
      sum(end$final_diag_true_detection_herd > end$nb_infected_herds_tested, na.rm = TRUE),
      sum(
        (end$nb_infected_herds_tested > 0L & !is.finite(end$herd_sensitivity_realized)) |
          (end$nb_infected_herds_tested == 0L & !is.na(end$herd_sensitivity_realized)),
        na.rm = TRUE
      ),
      sum(
        end$nb_infected_herds_tested > 0L &
          abs(end$herd_sensitivity_realized -
                end$final_diag_true_detection_herd / end$nb_infected_herds_tested) > 1e-12,
        na.rm = TRUE
      ),
      sum(end$final_diag_TP_herd > end$nb_infected_herds_tested, na.rm = TRUE),
      sum(
        end$nb_infected_herds_tested > 0L &
          abs(end$herd_positive_rate_strategy_realized -
                end$final_diag_TP_herd / end$nb_infected_herds_tested) > 1e-12,
        na.rm = TRUE
      ),
      sum((end$nb_infected_herds_all > 0L & (!is.finite(end$hse_scenario_program_expected) | end$hse_scenario_program_expected < 0 | end$hse_scenario_program_expected > 1)) |
            (end$nb_infected_herds_all == 0L & !is.na(end$hse_scenario_program_expected)), na.rm = TRUE),
      sum((end$nb_infected_herds_all > 0L & (!is.finite(end$hse_slaughter_program_expected) | end$hse_slaughter_program_expected < 0 | end$hse_slaughter_program_expected > 1)) |
            (end$nb_infected_herds_all == 0L & !is.na(end$hse_slaughter_program_expected)), na.rm = TRUE),
      sum((end$nb_infected_herds_all > 0L & (!is.finite(end$hse_whole_program_expected) | end$hse_whole_program_expected < 0 | end$hse_whole_program_expected > 1)) |
            (end$nb_infected_herds_all == 0L & !is.na(end$hse_whole_program_expected)), na.rm = TRUE),
      sum(end$nb_infected_herds_all > 0L & (end$hse_whole_program_expected + 1e-12 < end$hse_scenario_program_expected |
            end$hse_whole_program_expected + 1e-12 < end$hse_slaughter_program_expected), na.rm = TRUE),
      sum(end$nb_infected_herds_all > 0L & abs(
            end$hse_whole_program_realized * end$nb_infected_herds_all -
            (end$final_diag_true_detection_herd + end$detected_slaughter_herd - end$herd_doublepos)
          ) > 1e-12, na.rm = TRUE),
      sum(end$nb_bovins_abattoir != end$infected_slaughter_anim + end$noninfected_slaughter_anim, na.rm = TRUE),
      sum(end$infected_slaughter_anim != end$slaughter_TP_anim + end$slaughter_FN_anim, na.rm = TRUE),
      sum(end$noninfected_slaughter_anim != end$slaughter_TN_anim + end$slaughter_FP_anim, na.rm = TRUE),
      sum(end$slaughter_pos_anim != end$slaughter_TP_anim + end$slaughter_FP_anim, na.rm = TRUE),
      sum(end$slaughter_pos_herd != end$slaughter_TP_herd + end$slaughter_FP_herd, na.rm = TRUE),
      sum(end$nb_individual_samples_collected + 1e-12 < end$primary_sampled_animals, na.rm = TRUE),
      sum(end$nb_individual_samples_collected >
            end$primary_sampled_animals + end$nb_bovins_test2 + 1e-12, na.rm = TRUE),
      sum(!is.na(end$hse_serology_conditional_realized) &
            (!is.finite(end$hse_serology_conditional_realized) |
               end$hse_serology_conditional_realized < 0 |
               end$hse_serology_conditional_realized > 1), na.rm = TRUE),
      sum(!is.na(end$hse_tank_conditional_realized) &
            (!is.finite(end$hse_tank_conditional_realized) |
               end$hse_tank_conditional_realized < 0 |
               end$hse_tank_conditional_realized > 1), na.rm = TRUE),
      sum(abs(
        end$nb_bovins_abattus_facturables -
          pmax(
            0,
            end$cull_cattle_whole_herd_before_slaughter_exclusion -
              end$cull_cattle_already_slaughtered_excluded +
              end$cull_cattle_reactor_only
          )
      ) > 1e-10, na.rm = TRUE),
      sum(abs(
        end$nb_bovins_abattus_facturables -
          (
            end$cull_cattle_slaughter_triggered_payable +
            end$cull_cattle_farm_payable +
            end$cull_cattle_reactor_only
          )
      ) > 1e-10, na.rm = TRUE),
      sum(end$cull_cattle_already_slaughtered_excluded >
            end$cull_cattle_whole_herd_before_slaughter_exclusion + 1e-12, na.rm = TRUE),
      sum(abs(
        end$cost_culling_total -
          (
            end$cost_culling_slaughterhouse_total +
            end$cost_culling_farm_total +
            end$cost_culling_reactor_only_total
          )
      ) > 1e-8, na.rm = TRUE),
      sum(abs(end$cost_reconciliation_error) > 1e-10, na.rm = TRUE)
    )
  ) %>%
    mutate(ok = n_ecarts == 0)
}

flatten_params_for_export <- function(params) {
  flat <- unlist(params, recursive = TRUE, use.names = TRUE)
  tibble::tibble(
    parameter = names(flat),
    value = as.character(unname(flat))
  )
}

software_versions_for_export <- function() {
  package_versions <- vapply(
    required_packages,
    function(pkg) as.character(utils::packageVersion(pkg)),
    character(1)
  )
  rng <- RNGkind()
  rng_labels <- c("kind", "normal.kind", "sample.kind")[seq_along(rng)]
  si <- Sys.info()
  env_component <- c(
    "R_platform", "OS_sysname", "OS_release", "locale", "timezone",
    "data.table_threads", "rep_workers_default", "rep_workers_max", "max_upload_MB",
    "demography_method", "demography_reference_seed_component", "demography_sparse_seed_component"
  )
  env_value <- c(
    R.version$platform,
    as.character(si[["sysname"]] %||% NA_character_),
    as.character(si[["release"]] %||% NA_character_),
    paste(Sys.getlocale(), collapse = "; "),
    as.character(Sys.timezone() %||% NA_character_),
    as.character(data.table::getDTthreads()),
    as.character(BOVINE_REP_WORKERS_DEFAULT),
    as.character(BOVINE_REP_WORKERS_LIMIT),
    as.character(BOVINE_MAX_UPLOAD_MB),
    "stationary_age_profile_isotonic_annual_v1",
    "8801", "8802"
  )
  tibble::tibble(
    component = c(
      "engine", "application_build", "R", paste0("package:", required_packages),
      paste0("RNGkind:", rng_labels), env_component
    ),
    version = c(
      BOVINE_ENGINE_VERSION, BOVINE_APPLICATION_BUILD, R.version.string, unname(package_versions),
      unname(rng), env_value
    )
  )
}

apply_dairy_identification <- function(tub, dairy_raw, params) {
  enabled <- isTRUE(params$enable_bulk_milk)
  tub$is_dairy_herd <- FALSE
  empty_metrics <- tibble::tibble(
    bulk_milk_enabled = enabled,
    identification_source = if (enabled) as.character(params$dairy_identification_source %||% "inventory_category") else "not_used",
    n_model_herds = nrow(tub),
    n_herds_with_nonempty_category = sum(!is.na(tub$herd_category) & tub$herd_category != ""),
    n_dairy_ids_in_separate_file = if (is.null(dairy_raw)) 0L else nrow(dairy_raw),
    n_dairy_ids_matched = 0L,
    n_dairy_ids_unmatched = 0L,
    n_dairy_herds_identified = 0L
  )
  if (!enabled) {
    return(list(tub = tub, metrics = empty_metrics, unmatched_ids = tibble::tibble(herd_id = character(0))))
  }

  source <- as.character(params$dairy_identification_source %||% "inventory_category")
  if (!(source %in% c("inventory_category", "separate_file"))) {
    stop("Unknown dairy-herd identification source.", call. = FALSE)
  }

  if (identical(source, "inventory_category")) {
    category_value <- normalize_category_value(params$dairy_category_value %||% "")
    if (!nzchar(category_value)) {
      stop("For bulk-milk testing, specify the category value corresponding to dairy herds.", call. = FALSE)
    }
    if (!("herd_category" %in% names(tub)) || all(is.na(tub$herd_category) | tub$herd_category == "")) {
      stop("Bulk-milk testing uses the inventory category, but no usable herd category is available.", call. = FALSE)
    }
    tub$is_dairy_herd <- !is.na(tub$herd_category) &
      nzchar(tub$herd_category) &
      normalize_category_value(tub$herd_category) == category_value
    tub$is_dairy_herd[is.na(tub$is_dairy_herd)] <- FALSE
    n_dairy <- sum(tub$is_dairy_herd)
    if (n_dairy == 0L) {
      stop("No inventory herd matches the selected dairy category.", call. = FALSE)
    }
    metrics <- empty_metrics %>% mutate(
      identification_source = "inventory_category",
      n_dairy_herds_identified = as.integer(n_dairy)
    )
    return(list(tub = tub, metrics = metrics, unmatched_ids = tibble::tibble(herd_id = character(0))))
  }

  if (is.null(dairy_raw) || nrow(dairy_raw) == 0L) {
    stop("Bulk-milk testing uses a separate dairy-herd file, but that file is missing or empty.", call. = FALSE)
  }
  dairy_ids <- unique(stringr::str_trim(as.character(dairy_raw$herd_id)))
  dairy_ids <- dairy_ids[!is.na(dairy_ids) & dairy_ids != ""]
  matched <- dairy_ids[dairy_ids %in% tub$farmid]
  unmatched <- setdiff(dairy_ids, tub$farmid)
  if (length(matched) == 0L) {
    stop("No herd_id in the dairy-herd file matches the simulated population after exclusions.", call. = FALSE)
  }
  tub$is_dairy_herd <- tub$farmid %in% matched
  metrics <- empty_metrics %>% mutate(
    identification_source = "separate_file",
    n_dairy_ids_in_separate_file = as.integer(length(dairy_ids)),
    n_dairy_ids_matched = as.integer(length(matched)),
    n_dairy_ids_unmatched = as.integer(length(unmatched)),
    n_dairy_herds_identified = as.integer(sum(tub$is_dairy_herd))
  )
  list(
    tub = tub,
    metrics = metrics,
    unmatched_ids = tibble::tibble(herd_id = as.character(unmatched))
  )
}

simulation_static_signature <- function(params) {
  list(
    n_years = as.integer(params$n_years),
    # The reference turnover schedule is generated from the master seed.
    master_seed = as.integer(params$master_seed),
    demographic_algorithm = "stationary_age_profile_isotonic_annual_v1",
    test_age_min_days = as.integer(params$test_age_min_days),
    test_age_max_days = as.integer(params$test_age_max_days),
    inventory_reference_date = as.character(params$inventory_reference_date),
    exclude_belgian_fattening_0151 = isTRUE(params$exclude_belgian_fattening_0151),
    enable_bulk_milk = isTRUE(params$enable_bulk_milk),
    bulk_milk_program_mode = as.character(params$bulk_milk_program_mode %||% "combined"),
    dairy_identification_source = as.character(params$dairy_identification_source %||% "inventory_category"),
    dairy_category_value = as.character(params$dairy_category_value %||% ""),
    use_movements = if (is.null(params$use_movements)) TRUE else isTRUE(params$use_movements),
    consider_slaughter = isTRUE(params$consider_slaughter),
    slaughter_se_age_mode = as.character(params$slaughter_se_age_mode %||% "global"),
    slaughter_sp_age_mode = as.character(params$slaughter_sp_age_mode %||% "global")
  )
}



prepare_simulation_static <- function(tub_raw, extension8_raw, mouvements_raw,
                                      slaughter_raw, dairy_raw, params,
                                      progress_callback = NULL) {
  progress <- function(value, detail) {
    if (is.function(progress_callback)) progress_callback(value, detail)
    invisible(NULL)
  }

  progress(0.04, "Inventory: validating and indexing cattle...")
  tub <- prepare_tub(
    tub_raw,
    extension8_raw,
    params$inventory_reference_date,
    exclude_belgian_fattening_0151 = isTRUE(params$exclude_belgian_fattening_0151),
    test_age_min_days = params$test_age_min_days,
    test_age_max_days = params$test_age_max_days,
    progress_callback = function(frac, detail) {
      progress(0.04 + 0.24 * frac, detail)
    }
  )
  if (nrow(tub) == 0L) {
    stop("No usable herd remains after cleaning.", call. = FALSE)
  }

  slot_template <- attr(tub, "slot_template")
  if (is.null(slot_template) ||
      length(slot_template$herd_idx) != slot_template$n_slots) {
    stop("Internal core error: individual slots are missing after preparation.", call. = FALSE)
  }
  attr(tub, "slot_template") <- NULL

  progress(0.30, "Identifying dairy herds...")
  dairy_identification <- apply_dairy_identification(tub, dairy_raw, params)
  tub <- dairy_identification$tub

  age_demography <- build_age_demography(
    slot_template$age_months,
    as.integer(params$n_years),
    params$test_age_min_days,
    params$test_age_max_days,
    params$inventory_reference_date
  )

  progress(0.36, "Exact healthy reference: precomputing cattle × year...")
  healthy_reference <- core_build_reference(
    slot_template, age_demography, demographic_seed = params$master_seed
  )

  progress(0.54, "Slaughterhouse: validation and preparation...")
  slaughter_match_metrics <- make_slaughter_file_match_metrics(tub, slaughter_raw)
  if (isTRUE(params$consider_slaughter) &&
      slaughter_match_metrics$n_slaughter_herds_matched_model_population[[1]] == 0L) {
    stop(
      "No herd_id in the slaughterhouse file matches the simulated population after exclusions.",
      call. = FALSE
    )
  }
  use_age_slaughter <- isTRUE(params$consider_slaughter) &&
    slaughter_any_by_age(params)
  tub <- initialize_slaughter_inputs(tub)
  slaughter_engine <- prepare_slaughter_engine(
    slaughter_raw, tub, use_age = use_age_slaughter
  )
  if (isTRUE(params$consider_slaughter) && length(slaughter_engine$slaughter_by_year) == 0L) {
    stop("No year in the slaughterhouse file is usable after matching with the simulated population.", call. = FALSE)
  }

  use_movements <- if (is.null(params$use_movements)) TRUE else isTRUE(params$use_movements)
  if (use_movements) {
    progress(0.66, "Movements: matching and consolidating routes...")
    movement_engine <- prepare_movement_engine(mouvements_raw, tub)

    progress(0.94, "Movements: indexing by year...")
    if (length(movement_engine$mouvements_by_year) == 0L) {
      stop("No movement year is usable after preparation.", call. = FALSE)
    }
  } else {
    progress(0.66, "Movements: not simulated for this scenario...")
    movement_engine <- list(
      mouvements_by_year = list(),
      movement_input_check = tibble::tibble(
        n_movement_rows_valid_after_cleaning = 0L,
        n_movement_routes_after_consolidation = 0L,
        n_movement_duplicate_route_year_rows = 0L,
        n_movement_unique_sources = 0L,
        n_movement_unique_destinations = 0L,
        n_movement_rows_source_in_model_population = 0L,
        n_movement_rows_destination_in_model_population = 0L,
        n_movement_rows_both_herds_in_model_population = 0L,
        n_movement_rows_source_not_in_model_population = 0L,
        n_movement_rows_destination_not_in_model_population = 0L,
        n_movement_rows_n_gt_source_herdsize = 0L,
        n_movement_rows_n_gt_destination_herdsize = 0L,
        n_source_year_totals_gt_source_herdsize = 0L
      )
    )
  }

  progress(1.00, "Static preparation completed.")
  list(
    signature = simulation_static_signature(params),
    tub = tub,
    healthy_reference = healthy_reference,
    age_demography = age_demography,
    use_age_slaughter = use_age_slaughter,
    slaughter_match_metrics = slaughter_match_metrics,
    slaughter_by_year = slaughter_engine$slaughter_by_year,
    dairy_input_check = dairy_identification$metrics,
    dairy_unmatched_ids = dairy_identification$unmatched_ids,
    mouvements_by_year = movement_engine$mouvements_by_year,
    movement_input_check = movement_engine$movement_input_check
  )
}






run_simulation <- function(tub_raw, extension8_raw, mouvements_raw, slaughter_raw, dairy_raw,
                           params, prepared_static = NULL, progress_callback = NULL) {
  ensure_reference_self_checks()

  master_seed_num <- suppressWarnings(as.numeric(params$master_seed))
  if (length(master_seed_num) != 1L || !is.finite(master_seed_num) ||
      master_seed_num < 1 || master_seed_num != floor(master_seed_num) ||
      master_seed_num > 2000000000) {
    stop(
      "Random seed must be an integer between 1 and 2,000,000,000.",
      call. = FALSE
    )
  }
  params$master_seed <- as.integer(master_seed_num)

  if (isTRUE(params$enable_repopulation)) {
    delay <- suppressWarnings(as.numeric(params$repopulation_delay_years %||% 1L))
    if (length(delay) != 1L || !is.finite(delay) ||
        delay < 1 || delay != floor(delay)) {
      stop("Repopulation delay must be an integer >= 1.", call. = FALSE)
    }
    params$repopulation_delay_years <- as.integer(delay)
  }

  if (is.null(prepared_static)) {
    prepared_static <- prepare_simulation_static(
      tub_raw, extension8_raw, mouvements_raw, slaughter_raw, dairy_raw, params
    )
  } else if (!identical(
    prepared_static$signature,
    simulation_static_signature(params)
  )) {
    stop(
      "Internal error: the static cache does not match structural parameters.",
      call. = FALSE
    )
  }

  dim_ok <- validate_simulation_dimensions(params$n_rep, params$n_years)
  R <- dim_ok$n_rep
  Y <- dim_ok$n_years

  historical_sequences <- joint_historical_year_sequences(
    n_years = Y,
    n_rep = R,
    master_seed = params$master_seed,
    movement_years = names(prepared_static$mouvements_by_year),
    slaughter_years = names(prepared_static$slaughter_by_year),
    consider_slaughter = isTRUE(params$consider_slaughter),
    use_movements = if (is.null(params$use_movements)) TRUE else isTRUE(params$use_movements)
  )
  movement_seq <- historical_sequences$movement
  slaughter_seq <- historical_sequences$slaughter

  rep_runs <- run_rep_chunks(
    prepared_static = prepared_static,
    params = params,
    movement_seq = movement_seq,
    slaughter_seq = slaughter_seq,
    progress_callback = progress_callback
  )
  execution_info <- attr(rep_runs, "execution_info", exact = TRUE)

  collect_global_timing <- !identical(params$collect_timing_profile, FALSE)
  finalize_t0 <- if (collect_global_timing) unname(proc.time()[["elapsed"]]) else 0
  result <- core_finalize_results(
    rep_runs = rep_runs,
    prepared_static = prepared_static,
    params = params,
    movement_seq = movement_seq,
    slaughter_seq = slaughter_seq
  )
  result$execution_info <- execution_info
  if (collect_global_timing) {
    finalize_elapsed <- as.numeric(unname(proc.time()[["elapsed"]]) - finalize_t0)
    result$timing_profile <- dplyr::bind_rows(
      result$timing_profile,
      tibble::tibble(
        rep_id = NA_integer_,
        phase = "global_result_finalization",
        period = NA_integer_,
        timing_level = "global",
        elapsed_seconds = finalize_elapsed
      )
    )
  }
  result
}




epi_state_labels <- function(state_steps) {
  steps <- sort(unique(as.integer(state_steps)))
  if (length(steps) == 0L) return(character(0))
  last_step <- max(steps)
  vapply(steps, function(s) {
    if (s == 0L) return("Initial state")
    if (s == last_step) return(paste0("After surveillance Y", s))
    paste0("Start Y", s + 1L)
  }, character(1))
}



plot_box <- function(data, yvar, ylab, title) {
  plot_data <- data %>%
    filter(stage %in% c("begin", "final")) %>%
    mutate(state_step = if_else(stage == "final", as.integer(period), as.integer(period) - 1L))
  steps <- sort(unique(as.integer(plot_data$state_step)))
  labels <- epi_state_labels(steps)
  plot_data$state_label <- factor(labels[match(as.integer(plot_data$state_step), steps)], levels = labels)

  ggplot(plot_data, aes(x = state_label, y = .data[[yvar]])) +
    geom_boxplot() +
    labs(
      x = "Scenario state",
      y = ylab,
      title = title,
      subtitle = "The final point is the state after the last surveillance event; no additional annual transition is simulated after it."
    ) +
    theme_minimal(base_size = 13) +
    theme(axis.text.x = element_text(angle = 35, hjust = 1))
}



plot_annual_event_box <- function(data, yvar, ylab, title) {
  plot_data <- data %>% filter(stage == "end")
  ggplot(plot_data, aes(x = factor(period), y = .data[[yvar]])) +
    geom_boxplot() +
    labs(
      x = "Surveillance year",
      y = ylab,
      title = title,
      subtitle = "Displayed movement events are simulated epidemiological transitions and are therefore 0 in year 1. Historical movement data may still be used at baseline for risk classification when the risk filter is enabled."
    ) +
    theme_minimal(base_size = 13)
}


plot_median_iqr <- function(summary_quantiles) {
  plot_data <- summary_quantiles %>% arrange(state_step)
  steps <- as.integer(plot_data$state_step)
  labels <- as.character(plot_data$state_label)

  ggplot(plot_data, aes(x = state_step)) +
    geom_ribbon(aes(ymin = nb_positive_herds_p25, ymax = nb_positive_herds_p75), alpha = 0.25) +
    geom_line(aes(y = nb_positive_herds_median), linewidth = 1) +
    geom_point(aes(y = nb_positive_herds_median)) +
    scale_x_continuous(breaks = steps, labels = labels) +
    labs(
      x = "Scenario state",
      y = "Median and IQR of the number of infected herds",
      title = "Change in infected herds",
      subtitle = "The final state is recorded immediately after the last surveillance event, with no additional growth, ageing, or movements."
    ) +
    theme_minimal(base_size = 13) +
    theme(axis.text.x = element_text(angle = 35, hjust = 1))
}



plot_cost_total <- function(annual_outputs, stat = "median", currency_code = "EUR") {
  stat <- match.arg(stat, c("median", "mean", "iqr", "minmax"))
  currency_code <- resolve_currency_code(currency_code)
  currency_label <- currency_suffix(currency_code)

  y_col <- if (stat %in% c("mean", "minmax")) "cost_total_mean" else "cost_total_median"
  p <- ggplot(annual_outputs, aes(x = period))

  if (stat == "iqr") {
    p <- p + geom_ribbon(aes(ymin = cost_total_p25, ymax = cost_total_p75), alpha = 0.22)
  }
  if (stat == "minmax") {
    p <- p + geom_ribbon(aes(ymin = cost_total_min, ymax = cost_total_max), alpha = 0.18)
  }

  p +
    geom_line(aes(y = .data[[y_col]]), linewidth = 1.1) +
    geom_point(aes(y = .data[[y_col]]), size = 2.4) +
    scale_x_continuous(breaks = scales::pretty_breaks()) +
    scale_y_continuous(labels = scales::label_number(big.mark = " ", suffix = currency_label)) +
    labs(
      x = "Surveillance year",
      y = paste0("Total modelled cost (", currency_code, ") - ", cost_stat_label(stat)),
      title = paste0("Annual total modelled cost - ", cost_stat_label(stat)),
      subtitle = if (stat == "iqr") "The shaded area represents P25–P75." else if (stat == "minmax") "The shaded area represents minimum–maximum." else NULL
    ) +
    theme_minimal(base_size = 14) +
    theme(
      plot.title = element_text(face = "bold"),
      axis.text.x = element_text(angle = 0),
      panel.grid.minor = element_blank()
    )
}

plot_cost_breakdown <- function(annual_outputs, stat = "median", currency_code = "EUR") {
  stat <- match.arg(stat, c("median", "mean", "iqr", "minmax"))
  currency_code <- resolve_currency_code(currency_code)
  currency_label <- currency_suffix(currency_code)

  center_suffix <- if (stat %in% c("mean", "minmax")) "mean" else "median"
  low_suffix <- if (stat == "iqr") "p25" else if (stat == "minmax") "min" else center_suffix
  high_suffix <- if (stat == "iqr") "p75" else if (stat == "minmax") "max" else center_suffix
  has_interval <- stat %in% c("iqr", "minmax")

  active <- function(max_col) {
    max_col %in% names(annual_outputs) &&
      any(coalesce(annual_outputs[[max_col]], 0) > 0, na.rm = TRUE)
  }

  show_bulk <- active("bulk_milk_tested_max")
  show_conventional <- active("serology_primary_test_units_max")
  show_test2 <- active("nb_bovins_test2_max")
  show_vet <- active("nb_vet_sampling_visits_max")
  show_sampling <- active("nb_individual_samples_collected_max")

  normal_specs <- tibble::tribble(
    ~component, ~cost_prefix, ~show,
    "Conventional testing", "cost_test1_total", show_conventional,
    "Bulk-milk testing", "cost_bulk_milk_total", show_bulk,
    "Individual Test 2", "cost_test2_total", show_test2,
    "Sample collection", "cost_sample_collection_total", show_sampling,
    "Veterinary travel", "cost_vet_transport_total", show_vet
  ) %>%
    filter(show)

  normal_plots <- lapply(seq_len(nrow(normal_specs)), function(i) {
    spec <- normal_specs[i, , drop = FALSE]
    prefix <- spec$cost_prefix[[1]]
    nm <- spec$component[[1]]

    d <- annual_outputs %>%
      transmute(
        period,
        mid = .data[[paste0(prefix, "_", center_suffix)]],
        low = .data[[paste0(prefix, "_", low_suffix)]],
        high = .data[[paste0(prefix, "_", high_suffix)]]
      ) %>%
      mutate(label = format_cost_compact(mid, currency_code))

    p <- ggplot(d, aes(x = period, y = mid))
    if (has_interval) {
      p <- p + geom_ribbon(aes(ymin = low, ymax = high), alpha = 0.18)
    }

    p +
      geom_line(linewidth = 0.95) +
      geom_point(size = 2.0) +
      geom_text(aes(label = label), vjust = -0.85, size = 3.0, check_overlap = FALSE) +
      scale_x_continuous(breaks = seq_len(max(annual_outputs$period, na.rm = TRUE))) +
      scale_y_continuous(
        labels = scales::label_number(big.mark = " ", suffix = currency_label),
        expand = expansion(mult = c(0.05, 0.26))
      ) +
      labs(title = nm, x = NULL, y = paste0("Cost (", currency_code, ")")) +
      theme_minimal(base_size = 11.5) +
      theme(
        plot.title = element_text(face = "bold", size = 10.5, hjust = 0.5),
        axis.title.y = element_text(size = 9),
        axis.text = element_text(size = 8),
        axis.text.x = element_blank(),
        axis.ticks.x = element_blank(),
        panel.grid.minor = element_blank(),
        plot.margin = margin(2, 10, 2, 10)
      )
  })

  # Total culling cost.
  cull_total <- annual_outputs %>%
    transmute(
      period,
      mid = .data[[paste0("cost_culling_total_", center_suffix)]],
      low = .data[[paste0("cost_culling_total_", low_suffix)]],
      high = .data[[paste0("cost_culling_total_", high_suffix)]]
    ) %>%
    mutate(label = format_cost_compact(mid, currency_code))

  cull_positive <- c(cull_total$low, cull_total$mid, cull_total$high)
  cull_positive <- cull_positive[is.finite(cull_positive) & cull_positive > 0]
  cull_sigma <- if (length(cull_positive) > 0L) max(1, min(cull_positive) / 2) else 1

  cull_total_plot <- ggplot(cull_total, aes(x = period, y = mid))
  if (has_interval) {
    cull_total_plot <- cull_total_plot +
      geom_ribbon(aes(ymin = low, ymax = high), alpha = 0.18)
  }

  cull_total_plot <- cull_total_plot +
    geom_line(linewidth = 0.95) +
    geom_point(size = 2.0) +
    geom_text(aes(label = label), vjust = -0.85, size = 3.0, check_overlap = FALSE) +
    scale_x_continuous(breaks = seq_len(max(annual_outputs$period, na.rm = TRUE))) +
    scale_y_continuous(
      trans = scales::pseudo_log_trans(sigma = cull_sigma, base = 10),
      labels = scales::label_number(big.mark = " ", suffix = currency_label),
      expand = expansion(mult = c(0.05, 0.30))
    ) +
    labs(
      title = "Culling total",
      subtitle = "Pseudo-logarithmic scale preserves true zero values while keeping small non-zero costs visible.",
      x = NULL,
      y = paste0("Cost (", currency_code, ")")
    ) +
    theme_minimal(base_size = 11.5) +
    theme(
      plot.title = element_text(face = "bold", size = 10.5, hjust = 0.5),
      plot.subtitle = element_text(size = 8.1, hjust = 0.5),
      axis.title.y = element_text(size = 9),
      axis.text = element_text(size = 8),
      axis.text.x = element_blank(),
      axis.ticks.x = element_blank(),
      panel.grid.minor = element_blank(),
      plot.margin = margin(2, 10, 2, 10)
    )

  # Culling detail by mutually exclusive trigger.
  cull_detail <- annual_outputs %>%
    transmute(
      period,
      `Slaughterhouse detection` = .data[[paste0("cost_culling_slaughterhouse_total_", center_suffix)]],
      `On-farm detection only` = .data[[paste0("cost_culling_farm_total_", center_suffix)]],
      `Reactor only — no confirmed infected herd` = .data[[paste0("cost_culling_reactor_only_total_", center_suffix)]]
    ) %>%
    pivot_longer(-period, names_to = "trigger", values_to = "cost")

  detail_positive <- cull_detail$cost[is.finite(cull_detail$cost) & cull_detail$cost > 0]
  detail_sigma <- if (length(detail_positive) > 0L) max(1, min(detail_positive) / 2) else 1

  cull_detail_plot <- ggplot(
    cull_detail,
    aes(x = period, y = cost, linetype = trigger, shape = trigger, group = trigger)
  ) +
    geom_line(linewidth = 0.95) +
    geom_point(size = 2.3) +
    scale_x_continuous(breaks = seq_len(max(annual_outputs$period, na.rm = TRUE))) +
    scale_y_continuous(
      trans = scales::pseudo_log_trans(sigma = detail_sigma, base = 10),
      labels = scales::label_number(big.mark = " ", suffix = currency_label),
      expand = expansion(mult = c(0.05, 0.18))
    ) +
    labs(
      title = "Culling cost by detection route",
      subtitle = "Slaughterhouse-triggered culling is net of cattle already routinely slaughtered. Herds detected by both routes are included in the slaughterhouse-triggered line, and are never counted twice.",
      x = "Surveillance year",
      y = paste0("Cost (", currency_code, ")"),
      linetype = NULL,
      shape = NULL
    ) +
    theme_minimal(base_size = 11.5) +
    theme(
      plot.title = element_text(face = "bold", size = 10.5, hjust = 0.5),
      plot.subtitle = element_text(size = 8.1, hjust = 0.5),
      axis.title = element_text(size = 9),
      axis.text = element_text(size = 8),
      legend.position = "bottom",
      panel.grid.minor = element_blank(),
      plot.margin = margin(2, 10, 2, 10)
    )

  component_plots <- c(normal_plots, list(cull_total_plot, cull_detail_plot))
  n_panels <- length(component_plots)

  interval_text <- if (stat == "iqr") {
    "Line = median; shaded area = P25–P75."
  } else if (stat == "minmax") {
    "Line = mean; shaded area = minimum–maximum."
  } else if (stat == "median") {
    "Line = median."
  } else {
    "Line = mean."
  }

  note <- paste0(
    interval_text,
    " Inactive testing components are hidden. ",
    "Culling total is shown separately from the mutually exclusive trigger categories below. ",
    if (center_suffix == "median") {
      "Because medians are computed separately across repetitions, the median trigger components need not sum exactly to the median total."
    } else {
      "Mean trigger components sum to the mean total culling cost."
    }
  )

  grid::grid.newpage()
  lay <- grid::grid.layout(
    nrow = n_panels + 1L,
    ncol = 1L,
    heights = grid::unit(c(0.82, rep(1, n_panels)), "null")
  )
  grid::pushViewport(grid::viewport(layout = lay))

  grid::pushViewport(grid::viewport(layout.pos.row = 1L, layout.pos.col = 1L))
  grid::grid.text(
    paste0("Annual cost breakdown by component - ", cost_stat_label(stat)),
    x = grid::unit(0.01, "npc"),
    y = grid::unit(0.72, "npc"),
    just = c("left", "center"),
    gp = grid::gpar(fontsize = 14, fontface = "bold")
  )
  grid::grid.text(
    note,
    x = grid::unit(0.01, "npc"),
    y = grid::unit(0.22, "npc"),
    just = c("left", "center"),
    gp = grid::gpar(fontsize = 9.3)
  )
  grid::popViewport()

  for (i in seq_along(component_plots)) {
    print(
      component_plots[[i]],
      vp = grid::viewport(layout.pos.row = i + 1L, layout.pos.col = 1L)
    )
  }

  grid::popViewport()
  invisible(NULL)
}

# ---------------------------------------------------------------------
# Strategy comparison: cost, infection burden and HSe
# ---------------------------------------------------------------------
# The primary Pareto comparison uses two direct outcomes over the simulated
# horizon: mean cumulative cost and mean infected herd-years per repetition.
# Both are minimized. Expected whole-programme HSe in year 1 is reported
# separately as a simple measure of detection ability before strategies have
# changed the epidemiological state. Full-horizon HSe remains descriptive.
OPTIMIZATION_MAX_SCENARIOS <- 24L

parse_optimization_grid <- function(x, label, integer = FALSE, min_value = -Inf, max_value = Inf) {
  txt <- stringr::str_trim(as.character(x %||% ""))
  if (!nzchar(txt)) return(numeric(0))
  parts <- unlist(strsplit(txt, "[,;[:space:]]+"))
  parts <- parts[nzchar(parts)]
  vals <- suppressWarnings(as.numeric(parts))
  if (length(vals) == 0L || any(!is.finite(vals))) {
    stop(paste0(label, ": enter numeric values separated by commas."), call. = FALSE)
  }
  if (integer && any(abs(vals - round(vals)) > 1e-9)) {
    stop(paste0(label, ": all values must be integers."), call. = FALSE)
  }
  if (any(vals < min_value | vals > max_value)) {
    stop(paste0(label, ": values must be between ", min_value, " and ", max_value, "."), call. = FALSE)
  }
  sort(unique(if (integer) as.integer(round(vals)) else vals))
}

parse_optional_budget <- function(x, label = "Maximum mean cumulative cost") {
  txt <- stringr::str_trim(as.character(x %||% ""))
  if (!nzchar(txt)) return(NA_real_)

  # Spaces (including non-breaking spaces) may separate thousands. A decimal
  # comma is accepted, but comma-grouped values such as 1,000 are deliberately
  # rejected because they are ambiguous: they can mean either one or one thousand
  # depending on locale. Use 1000 or 1 000 for one thousand.
  txt <- gsub("[[:space:]\u00A0]", "", txt, perl = TRUE)
  if (grepl("^[+]?[0-9]{1,3}(,[0-9]{3})+$", txt, perl = TRUE)) {
    stop(
      paste0(
        label,
        ": ambiguous comma grouping. Use 1000 or 1 000 for one thousand; ",
        "use a comma only as the decimal separator (for example 1000,50)."
      ),
      call. = FALSE
    )
  }

  txt <- sub(",", ".", txt, fixed = TRUE)
  val <- suppressWarnings(as.numeric(txt))
  if (length(val) != 1L || !is.finite(val) || val < 0) {
    stop(paste0(label, ": enter a non-negative amount, or leave the field blank."), call. = FALSE)
  }
  val
}


validate_input_parser_reference_cases <- function() {
  # Currency selection is restricted to the fixed list exposed by the UI.
  if (!identical(resolve_currency_code("EUR"), "EUR") ||
      !identical(resolve_currency_code("XYZ"), "EUR") ||
      !identical(currency_suffix("XYZ"), " EUR")) {
    stop("Internal error: fixed currency-list validation failed.", call. = FALSE)
  }

  # Budget parsing accepts unambiguous plain/space-separated amounts and decimal
  # commas, while rejecting comma-grouped thousands such as 1,000.
  if (!isTRUE(all.equal(parse_optional_budget("1000"), 1000, tolerance = 0)) ||
      !isTRUE(all.equal(parse_optional_budget("1 000"), 1000, tolerance = 0)) ||
      !isTRUE(all.equal(parse_optional_budget("1000,50"), 1000.5, tolerance = 0))) {
    stop("Internal error: budget parser reference cases failed.", call. = FALSE)
  }
  ambiguous_failed <- tryCatch({
    parse_optional_budget("1,000")
    FALSE
  }, error = function(e) TRUE)
  if (!isTRUE(ambiguous_failed)) {
    stop("Internal error: ambiguous comma-grouped budget was not rejected.", call. = FALSE)
  }

  invisible(TRUE)
}


optimization_empty_metrics <- function() {
  tibble::tibble(
    cumulative_cost_mean = NA_real_, cumulative_cost_median = NA_real_,
    cumulative_cost_p25 = NA_real_, cumulative_cost_p75 = NA_real_,

    # Expected whole-programme HSe in year 1. This is evaluated before
    # candidate strategies can diverge through detection/removal or later
    # epidemiological transitions.
    hse_detection_year1_expected_weighted = NA_real_,
    hse_detection_year1_expected_p25 = NA_real_,
    hse_detection_year1_expected_p75 = NA_real_,

    # Expected and simulated whole-programme HSe over the full horizon.
    # These are descriptive because the infected population becomes
    # strategy-specific after surveillance starts.
    hse_expected_weighted = NA_real_, hse_realized_weighted = NA_real_,
    hse_expected_p25 = NA_real_, hse_expected_p75 = NA_real_,
    hse_realized_p25 = NA_real_, hse_realized_p75 = NA_real_,

    hse_diagnostic_conditional_expected_weighted = NA_real_,
    hse_diagnostic_conditional_expected_p25 = NA_real_,
    hse_diagnostic_conditional_expected_p75 = NA_real_,
    hse_diagnostic_scenario_expected_weighted = NA_real_,
    hse_diagnostic_scenario_expected_p25 = NA_real_,
    hse_diagnostic_scenario_expected_p75 = NA_real_,
    hse_slaughter_expected_weighted = NA_real_,
    hse_slaughter_expected_p25 = NA_real_,
    hse_slaughter_expected_p75 = NA_real_,
    hse_diagnostic_conditional_year1_weighted = NA_real_,

    # Infection burden. One infected herd present at one annual surveillance
    # state contributes one infected herd-year. Lower values are better.
    infected_herd_years = 0,
    infected_herd_years_mean = NA_real_,
    infected_herd_years_median = NA_real_,
    infected_herd_years_p25 = NA_real_,
    infected_herd_years_p75 = NA_real_,

    sampled_cattle_year1_mean = NA_real_,
    sampled_cattle_mean = NA_real_, sampled_cattle_median = NA_real_,
    sampled_cattle_p25 = NA_real_, sampled_cattle_p75 = NA_real_,
    serology_tested_herd_years_mean = NA_real_,
    sampled_cattle_per_serology_tested_herd_mean = NA_real_,
    sampled_cattle_per_serology_tested_herd_p25 = NA_real_,
    sampled_cattle_per_serology_tested_herd_p75 = NA_real_,
    effective_sampling_fraction_mean = NA_real_,
    effective_sampling_fraction_p25 = NA_real_,
    effective_sampling_fraction_p75 = NA_real_
  )
}

optimization_metrics_from_summaries <- function(all_summaries, return_rep_metrics = FALSE) {
  end <- all_summaries %>% filter(stage == "end")
  if (nrow(end) == 0L) {
    empty <- optimization_empty_metrics()
    if (isTRUE(return_rep_metrics)) {
      return(list(summary = empty, per_rep = tibble::tibble()))
    }
    return(empty)
  }

  # THREE OUTPUTS USED TO INTERPRET STRATEGIES
  #
  # 1) Expected whole-programme HSe in year 1:
  #    the expected probability that an infected herd present at the first
  #    surveillance round is truly detected by at least one active pathway
  #    (diagnostic and/or slaughterhouse). It is measured before surveillance
  #    strategies can change the epidemiological state.
  #
  # 2) Infected herd-years:
  #    one infected herd present at one annual surveillance state contributes
  #    one infected herd-year. The mean per repetition summarizes infection
  #    burden over the simulated horizon; lower values indicate better control.
  #
  # 3) Cumulative cost:
  #    annual modelled costs are summed over the full simulated horizon within
  #    each repetition, then summarized across repetitions.
  #
  # Full-horizon HSe is also retained, but is descriptive because surveillance
  # itself changes which infected herds remain in later years.

  rep_metrics <- end %>%
    group_by(rep_id) %>%
    summarise(
      cumulative_cost = sum(coalesce(cost_total, 0), na.rm = TRUE),
      # Components retained by repetition for economic audit (not a new model).
      cumulative_cost_test1 = sum(coalesce(cost_test1_total, 0), na.rm = TRUE),
      cumulative_cost_bulk_milk = sum(coalesce(cost_bulk_milk_total, 0), na.rm = TRUE),
      cumulative_cost_test2 = sum(coalesce(cost_test2_total, 0), na.rm = TRUE),
      cumulative_cost_testing = sum(coalesce(cost_testing_total, 0), na.rm = TRUE),
      cumulative_cost_vet_transport = sum(coalesce(cost_vet_transport_total, 0), na.rm = TRUE),
      cumulative_cost_sample_collection = sum(coalesce(cost_sample_collection_total, 0), na.rm = TRUE),
      cumulative_cost_sampling_operations = sum(coalesce(cost_sampling_operations_total, 0), na.rm = TRUE),
      cumulative_cost_culling = sum(coalesce(cost_culling_total, 0), na.rm = TRUE),
      cumulative_cost_culling_slaughterhouse = sum(coalesce(cost_culling_slaughterhouse_total, 0), na.rm = TRUE),
      cumulative_cost_culling_farm = sum(coalesce(cost_culling_farm_total, 0), na.rm = TRUE),
      cumulative_cost_culling_reactor_only = sum(coalesce(cost_culling_reactor_only_total, 0), na.rm = TRUE),
      cattle_culled_payable = sum(coalesce(nb_bovins_abattus_facturables, 0), na.rm = TRUE),
      infected_herd_years = sum(coalesce(nb_infected_herds_all, 0), na.rm = TRUE),

      infected_herds_year1 = sum(
        if_else(period == 1L, coalesce(nb_infected_herds_all, 0), 0),
        na.rm = TRUE
      ),
      whole_expected_num_year1 = sum(
        if_else(
          period == 1L,
          coalesce(hse_whole_program_expected, 0) * coalesce(nb_infected_herds_all, 0),
          0
        ),
        na.rm = TRUE
      ),

      whole_expected_num = sum(
        coalesce(hse_whole_program_expected, 0) * coalesce(nb_infected_herds_all, 0),
        na.rm = TRUE
      ),
      whole_realized_num = sum(
        coalesce(hse_whole_program_realized, 0) * coalesce(nb_infected_herds_all, 0),
        na.rm = TRUE
      ),
      diagnostic_scenario_expected_num = sum(
        coalesce(hse_scenario_program_expected, 0) * coalesce(nb_infected_herds_all, 0),
        na.rm = TRUE
      ),
      slaughter_expected_num = sum(
        coalesce(hse_slaughter_program_expected, 0) * coalesce(nb_infected_herds_all, 0),
        na.rm = TRUE
      ),
      diagnostic_tested_infected_herd_years = sum(
        coalesce(nb_infected_herds_tested, 0), na.rm = TRUE
      ),
      diagnostic_conditional_expected_num = sum(
        coalesce(herd_sensitivity_expected, 0) * coalesce(nb_infected_herds_tested, 0),
        na.rm = TRUE
      ),
      diagnostic_tested_infected_herd_years_year1 = sum(
        if_else(period == 1L, coalesce(nb_infected_herds_tested, 0), 0), na.rm = TRUE
      ),
      diagnostic_conditional_expected_num_year1 = sum(
        if_else(
          period == 1L,
          coalesce(herd_sensitivity_expected, 0) * coalesce(nb_infected_herds_tested, 0),
          0
        ),
        na.rm = TRUE
      ),

      # Conventional-serology sampling diagnostics. The denominator is
      # intentionally nb_serology_herds_tested, not nb_herds_tested, because
      # the latter also includes bulk-milk herds in combined programmes.
      sampled_cattle = sum(coalesce(nb_bovins_test1, 0), na.rm = TRUE),
      sampled_cattle_year1 = sum(if_else(period == 1L, coalesce(nb_bovins_test1, 0), 0), na.rm = TRUE),
      serology_tested_herd_years = sum(coalesce(nb_serology_herds_tested, 0), na.rm = TRUE),
      eligible_cattle_serology = sum(coalesce(nb_bovins_age_eligible_test1, 0), na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      hse_detection_year1_expected_rep = if_else(
        infected_herds_year1 > 0,
        whole_expected_num_year1 / infected_herds_year1,
        NA_real_
      ),
      hse_whole_expected_rep = if_else(
        infected_herd_years > 0, whole_expected_num / infected_herd_years, NA_real_
      ),
      hse_whole_realized_rep = if_else(
        infected_herd_years > 0, whole_realized_num / infected_herd_years, NA_real_
      ),
      hse_diagnostic_scenario_expected_rep = if_else(
        infected_herd_years > 0, diagnostic_scenario_expected_num / infected_herd_years, NA_real_
      ),
      hse_slaughter_expected_rep = if_else(
        infected_herd_years > 0, slaughter_expected_num / infected_herd_years, NA_real_
      ),
      hse_diagnostic_conditional_expected_rep = if_else(
        diagnostic_tested_infected_herd_years > 0,
        diagnostic_conditional_expected_num / diagnostic_tested_infected_herd_years,
        NA_real_
      ),
      sampled_cattle_per_serology_tested_herd = if_else(
        serology_tested_herd_years > 0,
        sampled_cattle / serology_tested_herd_years,
        NA_real_
      ),
      effective_sampling_fraction = if_else(
        eligible_cattle_serology > 0,
        sampled_cattle / eligible_cattle_serology,
        NA_real_
      )
    )

  infected_den <- sum(rep_metrics$infected_herd_years, na.rm = TRUE)
  infected_den_year1 <- sum(rep_metrics$infected_herds_year1, na.rm = TRUE)
  diagnostic_tested_den <- sum(rep_metrics$diagnostic_tested_infected_herd_years, na.rm = TRUE)
  diagnostic_tested_den_year1 <- sum(
    rep_metrics$diagnostic_tested_infected_herd_years_year1, na.rm = TRUE
  )

  summary_metrics <- tibble::tibble(
    cumulative_cost_mean = safe_stat(rep_metrics$cumulative_cost, mean),
    cumulative_cost_median = safe_stat(rep_metrics$cumulative_cost, median),
    cumulative_cost_p25 = safe_quantile(rep_metrics$cumulative_cost, 0.25),
    cumulative_cost_p75 = safe_quantile(rep_metrics$cumulative_cost, 0.75),

    # Expected whole-programme HSe in the first surveillance year.
    hse_detection_year1_expected_weighted = if (infected_den_year1 > 0) {
      sum(rep_metrics$whole_expected_num_year1, na.rm = TRUE) / infected_den_year1
    } else NA_real_,
    hse_detection_year1_expected_p25 = safe_quantile(
      rep_metrics$hse_detection_year1_expected_rep, 0.25
    ),
    hse_detection_year1_expected_p75 = safe_quantile(
      rep_metrics$hse_detection_year1_expected_rep, 0.75
    ),

    # Full-horizon programme HSe. Retained for interpretation; it is not used
    # for Pareto dominance because the later infected population is strategy-specific.
    hse_expected_weighted = if (infected_den > 0) {
      sum(rep_metrics$whole_expected_num, na.rm = TRUE) / infected_den
    } else NA_real_,
    hse_realized_weighted = if (infected_den > 0) {
      sum(rep_metrics$whole_realized_num, na.rm = TRUE) / infected_den
    } else NA_real_,
    hse_expected_p25 = safe_quantile(rep_metrics$hse_whole_expected_rep, 0.25),
    hse_expected_p75 = safe_quantile(rep_metrics$hse_whole_expected_rep, 0.75),
    hse_realized_p25 = safe_quantile(rep_metrics$hse_whole_realized_rep, 0.25),
    hse_realized_p75 = safe_quantile(rep_metrics$hse_whole_realized_rep, 0.75),

    hse_diagnostic_conditional_expected_weighted = if (diagnostic_tested_den > 0) {
      sum(rep_metrics$diagnostic_conditional_expected_num, na.rm = TRUE) / diagnostic_tested_den
    } else NA_real_,
    hse_diagnostic_conditional_expected_p25 = safe_quantile(
      rep_metrics$hse_diagnostic_conditional_expected_rep, 0.25
    ),
    hse_diagnostic_conditional_expected_p75 = safe_quantile(
      rep_metrics$hse_diagnostic_conditional_expected_rep, 0.75
    ),
    hse_diagnostic_scenario_expected_weighted = if (infected_den > 0) {
      sum(rep_metrics$diagnostic_scenario_expected_num, na.rm = TRUE) / infected_den
    } else NA_real_,
    hse_diagnostic_scenario_expected_p25 = safe_quantile(
      rep_metrics$hse_diagnostic_scenario_expected_rep, 0.25
    ),
    hse_diagnostic_scenario_expected_p75 = safe_quantile(
      rep_metrics$hse_diagnostic_scenario_expected_rep, 0.75
    ),
    hse_slaughter_expected_weighted = if (infected_den > 0) {
      sum(rep_metrics$slaughter_expected_num, na.rm = TRUE) / infected_den
    } else NA_real_,
    hse_slaughter_expected_p25 = safe_quantile(rep_metrics$hse_slaughter_expected_rep, 0.25),
    hse_slaughter_expected_p75 = safe_quantile(rep_metrics$hse_slaughter_expected_rep, 0.75),

    # Conditional year-1 diagnostic HSe remains a mechanistic sampling check.
    hse_diagnostic_conditional_year1_weighted = if (diagnostic_tested_den_year1 > 0) {
      sum(rep_metrics$diagnostic_conditional_expected_num_year1, na.rm = TRUE) /
        diagnostic_tested_den_year1
    } else NA_real_,

    # Infection burden over the simulated horizon. Lower values are better.
    infected_herd_years = as.numeric(infected_den),
    infected_herd_years_mean = safe_stat(rep_metrics$infected_herd_years, mean),
    infected_herd_years_median = safe_stat(rep_metrics$infected_herd_years, median),
    infected_herd_years_p25 = safe_quantile(rep_metrics$infected_herd_years, 0.25),
    infected_herd_years_p75 = safe_quantile(rep_metrics$infected_herd_years, 0.75),

    sampled_cattle_year1_mean = safe_stat(rep_metrics$sampled_cattle_year1, mean),
    sampled_cattle_mean = safe_stat(rep_metrics$sampled_cattle, mean),
    sampled_cattle_median = safe_stat(rep_metrics$sampled_cattle, median),
    sampled_cattle_p25 = safe_quantile(rep_metrics$sampled_cattle, 0.25),
    sampled_cattle_p75 = safe_quantile(rep_metrics$sampled_cattle, 0.75),
    serology_tested_herd_years_mean = safe_stat(rep_metrics$serology_tested_herd_years, mean),
    sampled_cattle_per_serology_tested_herd_mean = safe_stat(
      rep_metrics$sampled_cattle_per_serology_tested_herd, mean
    ),
    sampled_cattle_per_serology_tested_herd_p25 = safe_quantile(
      rep_metrics$sampled_cattle_per_serology_tested_herd, 0.25
    ),
    sampled_cattle_per_serology_tested_herd_p75 = safe_quantile(
      rep_metrics$sampled_cattle_per_serology_tested_herd, 0.75
    ),
    effective_sampling_fraction_mean = safe_stat(rep_metrics$effective_sampling_fraction, mean),
    effective_sampling_fraction_p25 = safe_quantile(rep_metrics$effective_sampling_fraction, 0.25),
    effective_sampling_fraction_p75 = safe_quantile(rep_metrics$effective_sampling_fraction, 0.75)
  )
  if (isTRUE(return_rep_metrics)) {
    # This is a return-format option only. Existing summary values are unchanged.
    return(list(summary = summary_metrics, per_rep = tibble::as_tibble(rep_metrics)))
  }
  summary_metrics
}

optimization_scenario_metrics <- function(res, return_rep_metrics = FALSE) {
  optimization_metrics_from_summaries(
    res$annual_summaries %||% res$all_summaries,
    return_rep_metrics = return_rep_metrics
  )
}

mark_pareto_cost_burden <- function(data,
                                    cost_col = "cumulative_cost_mean",
                                    burden_col = "infected_herd_years_mean") {
  out <- data
  out$pareto <- FALSE

  # The current scenario is a visual/reference point only and does not affect
  # the candidate Pareto frontier.
  is_reference <- if ("is_baseline" %in% names(out)) {
    !is.na(out$is_baseline) & out$is_baseline
  } else {
    rep(FALSE, nrow(out))
  }

  valid <- which(
    is.finite(out[[cost_col]]) &
      is.finite(out[[burden_col]]) &
      out$status == "OK" &
      !is_reference
  )

  # Both objectives are minimized: lower cost and fewer infected herd-years.
  for (i in valid) {
    dominated <- any(
      out[[cost_col]][valid] <= out[[cost_col]][i] &
        out[[burden_col]][valid] <= out[[burden_col]][i] &
        (out[[cost_col]][valid] < out[[cost_col]][i] |
           out[[burden_col]][valid] < out[[burden_col]][i])
    )
    out$pareto[i] <- !dominated
  }
  out
}

# Geometric knee on the non-dominated cost–burden frontier. Cost is normalized
# so that 0 is least expensive and 1 is most expensive. Infection burden is
# converted to a normalized benefit, where 0 is the highest burden and 1 is the
# lowest burden. The knee is the interior point farthest above the line joining
# the two endpoints. It is an indicative compromise, not a statistical optimum.
mark_knee_cost_burden <- function(data,
                                  cost_col = "cumulative_cost_mean",
                                  burden_col = "infected_herd_years_mean") {
  out <- data
  out$knee <- FALSE
  out$knee_strength <- NA_real_

  frontier <- out %>%
    filter(
      status == "OK", pareto,
      is.finite(.data[[cost_col]]),
      is.finite(.data[[burden_col]])
    ) %>%
    arrange(.data[[cost_col]], desc(.data[[burden_col]]))

  if (nrow(frontier) > 0L) {
    duplicate_xy <- duplicated(data.frame(
      cost = as.numeric(frontier[[cost_col]]),
      burden = as.numeric(frontier[[burden_col]])
    ))
    frontier <- frontier[!duplicate_xy, , drop = FALSE]
  }

  if (nrow(frontier) < 3L) return(out)

  x <- as.numeric(frontier[[cost_col]])
  burden <- as.numeric(frontier[[burden_col]])
  rx <- diff(range(x))
  rb <- diff(range(burden))
  if (!is.finite(rx) || !is.finite(rb) || rx <= 0 || rb <= 0) return(out)

  xn <- (x - min(x)) / rx
  benefit <- (max(burden) - burden) / rb
  distance <- (benefit - xn) / sqrt(2)
  distance[c(1L, length(distance))] <- -Inf

  k <- which.max(distance)
  if (length(k) != 1L || !is.finite(distance[k]) || distance[k] <= 1e-10) return(out)

  knee_cost <- x[k]
  knee_burden <- burden[k]
  is_reference <- if ("is_baseline" %in% names(out)) {
    !is.na(out$is_baseline) & out$is_baseline
  } else {
    rep(FALSE, nrow(out))
  }

  same_point <- out$status == "OK" & out$pareto & !is_reference &
    is.finite(out[[cost_col]]) & is.finite(out[[burden_col]]) &
    abs(out[[cost_col]] - knee_cost) <= max(1, abs(knee_cost)) * 1e-12 &
    abs(out[[burden_col]] - knee_burden) <= max(1, abs(knee_burden)) * 1e-12

  out$knee[same_point] <- TRUE
  out$knee_strength[same_point] <- as.numeric(distance[k])
  out
}

validate_optimization_sample_size_response <- function(data) {
  if (is.null(data) || nrow(data) == 0L || !("sample_n" %in% names(data))) return(invisible(TRUE))

  d <- data %>%
    filter(
      status == "OK", !is_baseline,
      is.finite(sample_n),
      is.finite(sampled_cattle_year1_mean),
      is.finite(hse_diagnostic_conditional_year1_weighted)
    )
  if (nrow(d) < 2L || dplyr::n_distinct(d$sample_n) < 2L) return(invisible(TRUE))

  # Compare only strategies that are identical in every explored dimension other
  # than requested conventional sample size.
  key_cols <- intersect(
    c("group_divisor", "pool_size", "bulk_pct", "bulk_followup_mode",
      "bulk_followup_n", "bulk_followup_percent"),
    names(d)
  )
  if (length(key_cols) == 0L) {
    d$.sample_check_key <- "all"
  } else {
    key_df <- d[, key_cols, drop = FALSE]
    d$.sample_check_key <- apply(key_df, 1L, function(r) {
      paste(ifelse(is.na(r), "<NA>", as.character(r)), collapse = "|")
    })
  }

  groups <- split(d, d$.sample_check_key)
  for (g in groups) {
    g <- g %>% arrange(sample_n)
    if (nrow(g) < 2L || dplyr::n_distinct(g$sample_n) < 2L) next

    # Multiple rows with the same sample_n can occur only through equivalent
    # displayed parameterisations. Collapse them before the monotonicity check.
    g <- g %>%
      group_by(sample_n) %>%
      summarise(
        sampled_year1 = mean(sampled_cattle_year1_mean, na.rm = TRUE),
        hse_year1 = mean(hse_diagnostic_conditional_year1_weighted, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      arrange(sample_n)

    if (any(diff(g$sampled_year1) < -1e-8, na.rm = TRUE)) {
      stop(
        "Internal optimization error: increasing the requested cattle sample size reduced the number of cattle actually sampled in year 1 under otherwise identical parameters.",
        call. = FALSE
      )
    }
    if (any(diff(g$hse_year1) < -1e-10, na.rm = TRUE)) {
      stop(
        "Internal optimization error: increasing the requested cattle sample size reduced year-1 expected conditional diagnostic HSe under otherwise identical parameters.",
        call. = FALSE
      )
    }
  }
  invisible(TRUE)
}

optimization_sampling_label <- function(mode, n, percent) {
  mode <- as.character(mode %||% "fixed")
  switch(
    mode,
    all = "all eligible cattle",
    percent = paste0(format(as.numeric(percent), trim = TRUE), "% of eligible cattle"),
    fixed = paste0("maximum ", as.integer(n), " cattle/selected herd"),
    mode
  )
}

format_optimization_short_summary <- function(params,
                                              baseline = FALSE,
                                              vary_group = FALSE,
                                              vary_sample = FALSE,
                                              vary_pool = FALSE,
                                              vary_bulk = FALSE,
                                              vary_follow = FALSE) {
  if (isTRUE(baseline)) return("Current scenario")

  parts <- character(0)

  # Compact labels intended for figures. Only parameters selected by the user
  # for evaluation are shown, so every displayed difference is meaningful.
  if (isTRUE(vary_sample)) {
    parts <- c(parts, paste0(as.integer(params$test1_sample_n), " cattle/herd"))
  }
  if (isTRUE(vary_group)) {
    parts <- c(parts, paste0(as.integer(params$group_divisor), " rotation groups"))
  }
  if (isTRUE(vary_pool)) {
    parts <- c(parts, paste0(as.integer(params$sample_pool_size), " cattle/pool"))
  }
  if (isTRUE(vary_bulk)) {
    parts <- c(
      parts,
      paste0(
        format(as.numeric(params$bulk_milk_annual_percent), trim = TRUE),
        "% dairy herds/year"
      )
    )
  }
  if (isTRUE(vary_follow)) {
    parts <- c(
      parts,
      paste0(as.integer(params$bulk_followup_sample_n), " cattle/bulk follow-up")
    )
  }

  if (length(parts) == 0L) return("Evaluated strategy")
  paste(parts, collapse = " · ")
}

optimization_strategy_key <- function(params) {
  paste(
    as.character(params$surveillance_program %||% "serology_only"),
    as.character(params$diagnostic_pathway %||% "individual"),
    as.integer(params$group_divisor %||% 1L),
    as.character(params$test1_sampling_mode %||% "fixed"),
    as.integer(params$test1_sample_n %||% 0L),
    sprintf("%.12g", as.numeric(params$test1_sample_percent %||% 0)),
    as.integer(params$sample_pool_size %||% 1L),
    sprintf("%.12g", as.numeric(params$bulk_milk_annual_percent %||% 0)),
    as.character(params$bulk_followup_sampling_mode %||% "all"),
    as.integer(params$bulk_followup_sample_n %||% 0L),
    sprintf("%.12g", as.numeric(params$bulk_followup_sample_percent %||% 0)),
    sep = "|"
  )
}

# Version allégée du calcul pour l'optimisation. Le moteur annuel est exactement
# le même (core_run_rep), avec les mêmes séquences historiques déterministes par répétition et les mêmes
# seeds. Seules les tables finales non nécessaires à la décision sont évitées.
run_optimization_metrics_fast <- function(prepared_static, params, progress_callback = NULL,
                                          return_rep_metrics = FALSE) {
  ensure_reference_self_checks()

  master_seed_num <- suppressWarnings(as.numeric(params$master_seed))
  if (length(master_seed_num) != 1L || !is.finite(master_seed_num) ||
      master_seed_num < 1 || master_seed_num != floor(master_seed_num) ||
      master_seed_num > 2000000000) {
    stop("Random seed must be an integer between 1 and 2,000,000,000.", call. = FALSE)
  }
  params$master_seed <- as.integer(master_seed_num)
  if (!identical(prepared_static$signature, simulation_static_signature(params))) {
    stop("Static preparation is no longer compatible with the strategy being evaluated.", call. = FALSE)
  }

  dim_ok <- validate_simulation_dimensions(params$n_rep, params$n_years)
  R <- dim_ok$n_rep
  Y <- dim_ok$n_years

  historical_sequences <- joint_historical_year_sequences(
    n_years = Y,
    n_rep = R,
    master_seed = params$master_seed,
    movement_years = names(prepared_static$mouvements_by_year),
    slaughter_years = names(prepared_static$slaughter_by_year),
    consider_slaughter = isTRUE(params$consider_slaughter),
    use_movements = if (is.null(params$use_movements)) TRUE else isTRUE(params$use_movements)
  )
  movement_seq <- historical_sequences$movement
  slaughter_seq <- historical_sequences$slaughter

  chunk_progress <- function(frac, detail) {
    if (is.function(progress_callback)) {
      done <- as.integer(round(max(0, min(1, frac)) * R))
      progress_callback(done, R)
    }
  }
  rep_parts <- run_rep_chunks(
    prepared_static = prepared_static, params = params,
    movement_seq = movement_seq, slaughter_seq = slaughter_seq,
    progress_callback = chunk_progress
  )
  annual_summaries <- tibble::as_tibble(data.table::rbindlist(
    lapply(rep_parts, `[[`, "annual_summaries"), use.names = TRUE, fill = TRUE
  ))
  rep_parts <- NULL

  summary_block_counts <- annual_summaries %>% count(period, stage, name = "n_rows")
  if (nrow(summary_block_counts) != Y ||
      any(summary_block_counts$n_rows != R) ||
      any(summary_block_counts$stage != "end") ||
      anyDuplicated(annual_summaries[c("period", "stage", "rep_id")]) > 0L) {
    stop("Internal optimization error: annual summaries are incomplete or duplicated.", call. = FALSE)
  }

  annual_summaries <- add_costs_to_summaries(annual_summaries, params)
  checks <- make_internal_checks_table(annual_summaries)
  if (any(!checks$ok)) {
    stop("An aggregated internal check failed while evaluating a strategy.", call. = FALSE)
  }
  optimization_metrics_from_summaries(
    annual_summaries,
    return_rep_metrics = return_rep_metrics
  )
}

# -----------------------------
# 2) Interface utilisateur
# -----------------------------

ui <- dashboardPage(
  dashboardHeader(title = "BovineSim"),
  dashboardSidebar(
    uiOutput("mode_controls_ui"),
    sidebarMenuOutput("sidebar_menu")
  ),
  dashboardBody(
    tags$head(
      tags$style(HTML("
        .content-wrapper, .right-side { background:#f4f6f8; }
        .content { padding:20px 22px 30px 22px; }
        .main-header .logo { font-weight:600; letter-spacing:.2px; }
        .main-header .navbar { box-shadow:0 1px 4px rgba(0,0,0,.10); }
        .main-sidebar { box-shadow:1px 0 5px rgba(0,0,0,.08); }
        .sidebar-menu > li > a { padding-top:13px; padding-bottom:13px; }

        .box {
          border-top:0 !important;
          border-radius:9px;
          border:1px solid #e0e5e9;
          box-shadow:0 2px 8px rgba(34,45,50,.06);
          /* Les menus Selectize sont positionnés hors du flux.
             overflow:hidden les tronquait au bord inférieur des panneaux. */
          overflow:visible;
          margin-bottom:20px;
        }
        .box.box-solid > .box-header { padding:13px 16px; }
        .box-header > .box-title { font-size:17px; font-weight:600; }
        .box-body { padding:17px; }

        /* Shared visual grammar across Data, Scenario, Results, Compare and Help:
           blue = neutral panel heading; navy = numbered Step 2 section;
           green/amber/red are reserved for meaningful status messages.
           This CSS is visual only and does not alter box state or simulation logic. */
        .box.box-solid.box-primary > .box-header,
        .box.box-solid.box-info > .box-header,
        .box.box-solid.box-success > .box-header,
        .box.box-solid.box-warning > .box-header {
          background:#327da6 !important;
          color:#fff !important;
          border-radius:8px 8px 0 0;
        }
        .box.box-solid.box-primary > .box-header .box-title,
        .box.box-solid.box-info > .box-header .box-title,
        .box.box-solid.box-success > .box-header .box-title,
        .box.box-solid.box-warning > .box-header .box-title,
        .box.box-solid > .box-header .btn-box-tool {
          color:#fff !important;
        }
        .box.box-solid.box-primary,
        .box.box-solid.box-info,
        .box.box-solid.box-success,
        .box.box-solid.box-warning {
          border-color:#dfe6ec !important;
        }
        /* Every collapsible shinydashboard box gets a visible text action, in both
           Simplified and Advanced modes. The native AdminLTE collapse button
           remains in charge of toggling: visual/accessibility change only. */
        .box.box-solid > .box-header .box-tools .btn-box-tool[data-widget=\"collapse\"] {
          display:inline-flex !important;
          align-items:center;
          justify-content:center;
          min-width:112px;
          min-height:31px;
          margin:-5px 0 -5px 8px;
          padding:5px 10px;
          border:1px solid rgba(255,255,255,.75);
          border-radius:5px;
          background:rgba(0,0,0,.12);
          color:#fff !important;
          font-size:12px;
          font-weight:700;
          line-height:1.2;
          white-space:nowrap;
          cursor:pointer;
        }
        .box.box-solid > .box-header .box-tools .btn-box-tool[data-widget=\"collapse\"]:hover,
        .box.box-solid > .box-header .box-tools .btn-box-tool[data-widget=\"collapse\"]:focus {
          background:rgba(0,0,0,.27);
          border-color:#fff;
          outline-offset:2px;
        }
        .box .box-tools .btn-box-tool[data-widget=\"collapse\"] > .fa {
          display:none !important;
        }
        .box .box-tools .btn-box-tool[data-widget=\"collapse\"]::after {
          content:\"Hide details ▲\";
          font-family:inherit;
          font-weight:700;
        }
        .box.collapsed-box .box-tools .btn-box-tool[data-widget=\"collapse\"]::after {
          content:\"Show details ▼\";
        }
        /* The main title and the labeled action must both remain legible. */
        .box.box-solid > .box-header { display:flex; align-items:center; gap:8px; }
        .box.box-solid > .box-header::before,
        .box.box-solid > .box-header::after { display:none; }
        .box.box-solid > .box-header .box-title {
          float:none;
          flex:1 1 auto;
          min-width:0;
        }
        .box.box-solid > .box-header .box-tools {
          position:static !important;
          float:none;
          flex:0 0 auto;
          margin-left:auto;
        }
        @media (max-width:650px) {
          .box.box-solid > .box-header .box-tools .btn-box-tool[data-widget=\"collapse\"] {
            min-width:96px;
            padding:5px 7px;
            font-size:11px;
          }
        }

        /* Explanatory panels are neutral; state indicators remain colored. */
        .status-info { border-left:4px solid #9bb1c0; }

        .step-banner {
          background:#fff;
          border:1px solid #dfe5e9;
          border-left:5px solid #3c8dbc;
          border-radius:8px;
          padding:14px 17px;
          margin-bottom:18px;
          line-height:1.5;
        }
        .step-banner h3 { margin:0 0 5px 0; font-size:20px; font-weight:600; }
        .step-banner p { margin:0; color:#55636e; }

        .guide-card {
          background:#fff;
          border:1px solid #e1e6ea;
          border-radius:8px;
          padding:15px 16px;
          margin-bottom:13px;
        }
        .guide-card h4 { margin:0 0 6px 0; font-weight:600; }
        .guide-card p { margin:3px 0; color:#596873; line-height:1.45; }
        .required-badge, .optional-badge, .expert-badge {
          display:inline-block;
          border-radius:12px;
          padding:2px 8px;
          margin-left:6px;
          font-size:11px;
          font-weight:600;
          vertical-align:middle;
        }
        .required-badge { background:#fce8e6; color:#a32d24; }
        .optional-badge { background:#edf1f4; color:#596873; }
        .expert-badge { background:#e8f1f8; color:#2f6f9f; }

        .status-panel {
          padding:13px 15px;
          border:1px solid #dce3e8;
          border-radius:7px;
          background:#fff;
          margin-bottom:12px;
          line-height:1.55;
        }
        .status-ok { border-left:4px solid #00a65a; }
        .status-warn { border-left:4px solid #f39c12; }
        .status-error { border-left:4px solid #dd4b39; }

        .decision-hero {
          border:2px solid #00a65a;
          border-radius:10px;
          background:#f7fff9;
          padding:18px 20px;
          margin:8px 0 14px 0;
        }
        .decision-hero-title {
          font-size:20px;
          font-weight:700;
          color:#176b3a;
          margin-bottom:4px;
        }
        .decision-hero-subtitle {
          color:#5a6770;
          font-size:13px;
          margin-bottom:14px;
        }
        .decision-metrics {
          display:flex;
          flex-wrap:wrap;
          gap:10px;
          margin-top:8px;
        }
        .decision-metric {
          flex:1 1 190px;
          min-width:170px;
          background:#fff;
          border:1px solid #dfe7e2;
          border-radius:8px;
          padding:11px 13px;
        }
        .decision-metric-label {
          display:block;
          color:#687680;
          font-size:12px;
          margin-bottom:2px;
        }
        .decision-metric-value {
          display:block;
          color:#263238;
          font-size:18px;
          font-weight:700;
          line-height:1.25;
        }
        .decision-secondary {
          border:1px solid #dce3e8;
          border-left:4px solid #3c8dbc;
          border-radius:8px;
          background:#fff;
          padding:13px 15px;
          margin:10px 0;
        }
        .decision-secondary-title {
          font-weight:700;
          color:#2f5f7a;
          margin-bottom:5px;
        }

        .plain-help {
          color:#61707a;
          font-size:13px;
          line-height:1.5;
          margin-top:5px;
          margin-bottom:12px;
        }
        .plain-help strong { color:#46535d; }

        .advanced-wrapper {
          background:#fafbfc;
          border:1px solid #e1e6ea;
          border-radius:8px;
          padding:14px;
          margin-top:12px;
        }

        .mode-sidebar-controls {
          margin:12px 10px 8px 10px;
          padding:11px 12px;
          border-radius:7px;
          background:rgba(255,255,255,.08);
          color:#e7eef3;
        }
        .mode-sidebar-title { font-weight:700; margin-bottom:5px; }
        .mode-sidebar-help { font-size:11px; line-height:1.35; color:#b8c7ce; margin-bottom:8px; }
        .mode-sidebar-controls .btn { width:100%; }

        .mode-landing {
          max-width:1050px;
          margin:25px auto 40px auto;
          padding:8px 12px;
        }
        .mode-landing-title {
          text-align:center;
          font-size:30px;
          font-weight:700;
          margin:10px 0 8px 0;
          color:#263238;
        }
        .mode-landing-subtitle {
          text-align:center;
          color:#60717c;
          font-size:16px;
          line-height:1.55;
          margin:0 auto 24px auto;
          max-width:780px;
        }
        .mode-choice-card {
          background:#fff;
          border:1px solid #dfe5e9;
          border-radius:12px;
          padding:22px 22px 20px 22px;
          min-height:240px;
          box-shadow:0 3px 12px rgba(34,45,50,.07);
          margin-bottom:18px;
        }
        .mode-choice-card.guided { border-top:5px solid #00a65a; }
        .mode-choice-card.advanced { border-top:5px solid #3c8dbc; }
        .mode-choice-card h3 { margin-top:3px; font-weight:700; }
        .mode-choice-card ul { padding-left:20px; line-height:1.55; color:#52636e; }
        .mode-choice-card .btn { width:100%; margin-top:10px; padding:13px 16px; font-size:17px; }
        .mode-choice-note {
          background:#f8fafb;
          border:1px solid #dfe5e9;
          border-radius:8px;
          padding:13px 15px;
          margin-top:5px;
          color:#596873;
          line-height:1.5;
        }
        .guided-mode-note {
          background:#f7fbf8;
          border:1px solid #d9eadf;
          border-left:4px solid #00a65a;
          border-radius:7px;
          padding:11px 13px;
          margin-top:8px;
          line-height:1.5;
        }
        .guided-required {
          background:#fff8e8;
          border:1px solid #f0d89b;
          border-left:4px solid #f39c12;
          border-radius:7px;
          padding:11px 13px;
          margin-top:8px;
          line-height:1.5;
        }

        .scenario-summary, .result-explanation {
          background:#fff;
          border:1px solid #dfe5e9;
          border-radius:8px;
          padding:16px 18px;
          margin-bottom:16px;
          line-height:1.55;
        }
        .scenario-summary h4, .result-explanation h4 {
          margin:0 0 10px 0;
          font-weight:600;
        }
        .scenario-summary ul, .result-explanation ul { margin-bottom:5px; }
        .result-explanation .key-number { font-weight:700; font-size:17px; }

        .results-summary .small-box {
          border-radius:8px;
          box-shadow:0 2px 8px rgba(34,45,50,.08);
          overflow:hidden;
        }
        .results-summary .small-box h3 { font-size:28px; }
        .results-summary .small-box p {
          white-space:normal;
          line-height:1.35;
          min-height:38px;
        }


        /* Format help is available on demand; uploader controls stay visible. */
        .file-format-details {
          margin:10px 0 14px;
          padding:10px 13px;
          border:1px solid #dfe6eb;
          border-radius:7px;
          background:#f8fafb;
          line-height:1.5;
        }
        .file-format-details > summary {
          cursor:pointer;
          color:#285f80;
          font-weight:600;
          list-style-position:inside;
        }
        .file-format-details[open] > summary { margin-bottom:11px; }
        .file-format-details table { background:#fff; }
        .file-format-details:focus-within { border-color:#6f8fa8; }
        .scenario-section-title {
          display:flex;
          align-items:baseline;
          gap:10px;
          margin:19px 0 12px;
          padding-bottom:8px;
          border-bottom:2px solid #d3dfe7;
          color:#254d69;
          font-size:18px;
          font-weight:700;
        }
        .scenario-section-title .scenario-section-num {
          font-size:12px;
          color:#fff;
          background:#315f7c;
          padding:3px 8px;
          border-radius:4px;
          letter-spacing:.06em;
        }
        /* Place the short live explanation next to its rotation input. */
        .rotation-inline-help {
          font-size:13px;
          line-height:1.45;
          color:#536571;
          margin-top:-8px;
          margin-bottom:12px;
        }
        .advanced-science-note { margin:4px 0 14px; }
        /* Compact form requirements appear without an extra click. */
        .file-format-essentials {
          font-size:13px;
          color:#415363;
          line-height:1.5;
          margin:5px 0 8px;
        }
        .file-format-details > summary {
          text-decoration:underline;
          text-underline-offset:3px;
        }
        .results-at-a-glance-header {
          display:flex;
          justify-content:space-between;
          align-items:baseline;
          gap:12px;
          flex-wrap:wrap;
          font-size:16px;
          margin:10px 0 12px;
          color:#243745;
        }
        .results-at-a-glance-header > span {
          font-size:13px;
          color:#526979;
        }
        .results-cost-warning {
          padding:10px 14px;
          margin:0 0 14px;
          border:1px solid #eacb90;
          border-left:4px solid #d28d21;
          background:#fffaf0;
          border-radius:5px;
          color:#6a4c24;
        }
        .results-more-details {
          margin:0 0 18px;
          border:1px solid #dce5ea;
          border-radius:8px;
          background:#f8fafb;
          padding:10px 14px;
        }
        .results-more-details > summary {
          cursor:pointer;
          font-weight:600;
          color:#255d80;
          text-decoration:underline;
          text-underline-offset:3px;
        }
        .results-more-details > .result-explanation {
          margin:12px 0 2px;
        }
        .result-kpi-grid {
          display:grid;
          grid-template-columns:repeat(4,minmax(0,1fr));
          gap:12px;
          margin:0 0 14px;
        }
        .result-kpi-card {
          background:#fff;
          border:1px solid #dce4e9;
          border-radius:9px;
          border-top:3px solid #4e8cad;
          padding:14px 15px;
          min-width:0;
        }
        .result-kpi-label {
          display:block;
          font-size:13px;
          font-weight:600;
          color:#5b6f7b;
          margin-bottom:5px;
        }
        .result-kpi-value {
          display:block;
          font-size:27px;
          font-weight:700;
          color:#243745;
          line-height:1.25;
          word-wrap:break-word;
        }
        .result-kpi-detail {
          display:block;
          margin-top:7px;
          font-size:12px;
          line-height:1.5;
          color:#455d6b;
          min-height:54px;
        }
        .result-kpi-stats {
          border-top:1px solid #e6ebef;
          margin-top:12px;
          padding-top:10px;
          display:grid;
          grid-template-columns:repeat(4,minmax(0,1fr));
          gap:7px;
        }
        .result-kpi-stat {
          display:flex;
          flex-direction:column;
          align-items:flex-start;
          gap:3px;
          font-size:12px;
          min-width:0;
          color:#273f4d;
        }
        .result-kpi-stat-label {
          font-size:11px;
          color:#657785;
        }
        .result-kpi-stat strong {
          font-size:13px;
          overflow-wrap:anywhere;
        }
        .result-kpi-footnote {
          font-size:13px;
          line-height:1.55;
          color:#4e606c;
          margin:0 0 17px;
        }
        @media(max-width:1200px) {
          .result-kpi-grid { grid-template-columns:repeat(2,minmax(0,1fr)); }
        }
        @media(max-width:650px) {
          .result-kpi-grid { grid-template-columns:1fr; }
          .scenario-section-title { flex-wrap:wrap; }
          .scenario-section-title .scenario-section-hint { margin-left:0; }
        }

        .nav-tabs {
          border-bottom:1px solid #dfe5ea;
          margin-bottom:12px;
        }
        .nav-tabs > li > a {
          border-radius:6px 6px 0 0;
          padding:10px 13px;
          color:#465461;
        }
        .nav-tabs > li.active > a,
        .nav-tabs > li.active > a:hover,
        .nav-tabs > li.active > a:focus { font-weight:600; }

        .form-control, .selectize-input {
          border-radius:6px !important;
          border-color:#cfd8df;
          box-shadow:none;
        }
        .form-control:focus, .selectize-input.focus {
          border-color:#6f8fa8;
          box-shadow:0 0 0 2px rgba(111,143,168,.12);
        }

        /* Listes déroulantes Shiny / Selectize : visibles au-dessus des boxes
           et défilables lorsqu'un fichier contient beaucoup de colonnes. */
        .box-body, .status-panel, .advanced-wrapper { overflow:visible; }
        .selectize-control.dropdown-active {
          position:relative;
          z-index:10000;
        }
        .selectize-dropdown {
          z-index:10001 !important;
        }
        .selectize-dropdown-content {
          max-height:320px;
          overflow-y:auto;
          overflow-x:hidden;
        }
        .btn { border-radius:6px; font-weight:600; }
        .run-button {
          padding:16px 38px;
          font-size:20px;
          min-width:360px;
          min-height:58px;
          box-shadow:0 3px 8px rgba(34,45,50,.16);
        }
        .run-action { text-align:center; margin-top:18px; margin-bottom:8px; }
        .download-row {
          display:flex;
          gap:10px;
          flex-wrap:wrap;
          margin-top:12px;
        }

        .plot-note {
          margin-top:8px;
          padding:10px 12px;
          border-left:4px solid #b8c4cc;
          background:#f8fafb;
          color:#58656f;
          font-size:13px;
          line-height:1.45;
        }

        .glossary dt { font-weight:600; margin-top:10px; }
        .glossary dd { margin-left:0; color:#5d6b75; line-height:1.45; }

        table.dataTable { font-size:13px; }
        .dataTables_wrapper .dataTables_filter input,
        .dataTables_wrapper .dataTables_length select {
          border:1px solid #cfd8df;
          border-radius:5px;
          padding:4px 6px;
        }
        h4 { margin-top:18px; font-weight:600; }
        hr { border-top-color:#e5e9ed; }
      ")),
      tags$script(HTML("
        // Keep assistive-technology descriptions synchronized with AdminLTE.
        // Event delegation also works for UI elements inserted by Shiny.
        function updateBovinePanelActions() {
          $('.box > .box-header .box-tools [data-widget=collapse]').each(function() {
            var panel = $(this).closest('.box');
            var closed = panel.hasClass('collapsed-box');
            var heading = $.trim(panel.children('.box-header').find('.box-title').first().text());
            var label = (closed ? 'Show ' : 'Hide ') + (heading || 'section') + ' details';
            $(this).attr('aria-label', label)
              .attr('aria-expanded', closed ? 'false' : 'true')
              .attr('title', label);
          });
        }
        $(document).on('click', '.box .box-tools [data-widget=collapse]', function() {
          setTimeout(updateBovinePanelActions, 0);
        });
        $(document).on('shiny:connected shiny:value', function() {
          setTimeout(updateBovinePanelActions, 0);
        });

        function toggleSlaughterResults(enabled) {
          var values = ['slaughter_plot_tab', 'slaughter_table_tab', 'slaughter_years_tab'];
          values.forEach(function(value) {
            var link = $('a[data-value=\"' + value + '\"]');
            if (!link.length) return;
            var item = link.closest('li');
            var wasActive = item.hasClass('active');
            item.toggle(enabled);
            if (!enabled && wasActive) {
              var tabset = link.closest('ul.nav-tabs');
              var fallback = tabset.find('li:visible a').first();
              if (fallback.length) fallback.tab('show');
            }
          });
        }
        $(document).on('change', '#consider_slaughter', function() {
          toggleSlaughterResults($(this).is(':checked'));
        });
        $(document).on('shiny:connected', function() {
          setTimeout(function() {
            toggleSlaughterResults($('#consider_slaughter').is(':checked'));
          }, 100);
        });
      "))
    ),

    tags$div(style = "display:none;", textInput("app_mode", NULL, value = "")),

    tabItems(
      # ==============================================================
      # MODE CHOICE
      # ==============================================================
      tabItem(
        tabName = "start",
        tags$div(
          class = "mode-landing",
          tags$div(class = "mode-landing-title", "BovineSim — cattle surveillance simulator"),
          tags$div(
            class = "mode-landing-subtitle",
            "Simulate and compare cattle disease surveillance strategies. Choose a mode to begin."
          ),
          fluidRow(
            column(
              6,
              tags$div(
                class = "mode-choice-card guided",
                h3("Simplified mode"),
                p("Quick setup for standard surveillance simulations."),
                tags$ul(
                  tags$li("Fixed parameter values"),
                  tags$li("Fewer settings"),
                  tags$li("Quick to configure")
                ),
                actionButton("choose_guided", "Start simplified mode", icon = icon("sliders"), class = "btn-success btn-lg")
              )
            ),
            column(
              6,
              tags$div(
                class = "mode-choice-card advanced",
                h3("Advanced mode"),
                p("Full control for research and complex analyses."),
                tags$ul(
                  tags$li("Distribution-based parameters"),
                  tags$li("Risk targeting and repopulation"),
                  tags$li("Strategy comparison and diagnostics")
                ),
                actionButton("choose_advanced", "Start advanced mode", icon = icon("flask"), class = "btn-primary btn-lg")
              )
            )
          ),
          tags$div(
            class = "mode-choice-note",
            "Both modes use the same stochastic simulation engine."
          )
        )
      ),

      # ==============================================================
      # INTRODUCTION
      # ==============================================================
      tabItem(
        tabName = "introduction",
        tags$div(
          class = "step-banner",
          h3("Introduction — purpose and model overview"),
          conditionalPanel(
            "input.app_mode == 'guided'",
            p("Simplified mode evaluates cattle-surveillance programmes with fixed scientific parameter values in a stochastic, multi-year Monte Carlo simulation.")
          ),
          conditionalPanel(
            "input.app_mode == 'advanced'",
            p("This application simulates infection dynamics and the performance of different surveillance strategies at herd and cattle level. It compares detection capability, operational consequences and costs in a stochastic, multi-year and reproducible framework.")
          )
        ),

        conditionalPanel(
          "input.app_mode == 'guided'",
          fluidRow(
            box(
              width = 12, title = "What Simplified mode simulates", status = "primary", solidHeader = TRUE,
              p("The model starts from an individual cattle inventory and follows infection and diagnostic surveillance over several years and Monte Carlo repetitions."),
              tags$ul(
                tags$li(tags$strong("Population and infection: "), "herd infection at baseline, within-herd prevalence, annual within-herd progression and cattle ageing."),
                tags$li(tags$strong("Between-herd spread: "), "historical cattle movements can be included or omitted. When omitted, no movement-mediated transmission occurs between herds."),
                tags$li(tags$strong("Diagnostic surveillance: "), "individual serology, pooled serology, bulk-milk surveillance and individual follow-up after a positive screening result."),
                tags$li(tags$strong("Fixed scientific inputs: "), "epidemiological and diagnostic parameter values are constant across repetitions and years; infection and test outcomes remain stochastic."),
                tags$li(tags$strong("Results: "), "infected herds, diagnostic herd sensitivity, operational testing counts and optional modelled costs.")
              )
            )
          ),
          fluidRow(
            box(
              width = 12, title = "Simplified workflow", status = "success", solidHeader = TRUE,
              tags$table(
                class = "table table-bordered table-striped",
                tags$thead(tags$tr(tags$th("Step"), tags$th("What to do"), tags$th("What you obtain"))),
                tags$tbody(
                  tags$tr(tags$td(tags$strong("1. Data")), tags$td("Load the cattle inventory. Add movements only if between-herd transmission is required. Identify dairy herds when bulk-milk surveillance is used."), tags$td("A validated simulation population.")),
                  tags$tr(tags$td(tags$strong("2. Scenario")), tags$td("Choose the surveillance programme, sampling design, fixed scientific values, horizon and repetitions."), tags$td("A transparent fixed-parameter scenario.")),
                  tags$tr(tags$td(tags$strong("3. Results")), tags$td("Review the concise epidemiological, diagnostic and cost summaries."), tags$td("A direct summary of the mechanisms actually simulated.")),
                  tags$tr(tags$td(tags$strong("Help")), tags$td("Review definitions and Simplified-mode assumptions."), tags$td("Reference material for interpretation."))
                )
              )
            )
          ),
          fluidRow(
            box(
              width = 12, title = "Recommended workflow", status = "success", solidHeader = TRUE,
              tags$ol(
                tags$li("Verify that the inventory represents the population and reference date you want to analyse."),
                tags$li("Decide whether between-herd movements should contribute to infection spread."),
                tags$li("Choose the diagnostic programme and enter fixed performance values appropriate to your protocol."),
                tags$li("Use enough Monte Carlo repetitions for the results to stabilise and keep the random seed for reproducibility."),
                tags$li("Interpret only the outputs shown for the selected Simplified scenario and document the fixed assumptions used.")
              )
            )
          )
        ),

        conditionalPanel(
          "input.app_mode == 'advanced'",
          fluidRow(
            box(
              width = 12, title = "What is the model for?", status = "primary", solidHeader = TRUE,
              p("The model is designed to support the evaluation of surveillance scenarios. From a cattle inventory, herd movements and, when available, slaughterhouse data, it builds a reference population and simulates infection, surveillance and their consequences over multiple years and Monte Carlo repetitions."),
              tags$ul(
                tags$li(tags$strong("Epidemiological dynamics: "), "initial infection of herds, within-herd progression, movement of infected cattle, ageing and repopulation according to the scenario."),
                tags$li(tags$strong("Surveillance: "), "individual or pooled serology, bulk-milk surveillance in dairy herds, individual follow-up and slaughterhouse surveillance."),
                tags$li(tags$strong("Performance: "), "expected and simulated herd sensitivities, true and false detections, and sensitivity of the complete surveillance programme."),
                tags$li(tags$strong("Economics: "), "costs of laboratory analyses, sampling, veterinary visits and slaughtered cattle."),
                tags$li(tags$strong("Comparison: "), "Monte Carlo repetitions, cumulative cost, infected herd-years and expected HSe in year 1.")
              )
            )
          ),
          fluidRow(
            box(
              width = 12, title = "How the model is structured", status = "primary", solidHeader = TRUE,
              tags$table(
                class = "table table-bordered table-striped",
                tags$thead(tags$tr(tags$th("Step"), tags$th("Purpose"), tags$th("Output"))),
                tags$tbody(
                  tags$tr(tags$td(tags$strong("1. Data")), tags$td("Load files and map inventory, movement and optional-file columns."), tags$td("A validated reference population ready for simulation.")),
                  tags$tr(tags$td(tags$strong("2. Scenario")), tags$td("Define the surveillance programme and epidemiological, diagnostic and economic parameters, using either deterministic values or distributions."), tags$td("A fully specified and reproducible scenario.")),
                  tags$tr(tags$td(tags$strong("3. Results")), tags$td("Summary of repetitions and simulated years."), tags$td("Detections, HSe, population counts, slaughter and costs.")),
                  tags$tr(tags$td(tags$strong("4. Strategy comparison")), tags$td("Evaluate multiple strategies by varying only the selected parameters."), tags$td("Compare cumulative cost and infected herd-years; report year-1 HSe separately as detection ability.")),
                  tags$tr(tags$td(tags$strong("5. Scientific audit")), tags$td("Optional consistency checks and diagnostics."), tags$td("Detailed traceability for scientific review.")),
                  tags$tr(tags$td(tags$strong("6. Help")), tags$td("Detailed definitions and assumptions."), tags$td("Reference material for interpreting parameters and indicators correctly."))
                )
              )
            )
          ),
          fluidRow(
            box(
              width = 12, title = "Recommended workflow", status = "success", solidHeader = TRUE,
              tags$ol(
                tags$li("First verify that your files represent the population and period you want to study."),
                tags$li("In the Scenario tab, first define the epidemiological assumptions, then the surveillance programme and diagnostic performance."),
                tags$li("Choose enough repetitions to stabilise stochastic indicators and set a master random seed to make the scenario reproducible."),
                tags$li("Review the consistency checks before interpreting or exporting results, and document the assumptions used together with the outputs.")
              )
            )
          )
        )
      ),

      # ==============================================================
      # 1. DONNÉES
      # ==============================================================
      tabItem(
        tabName = "data",
        tags$div(
          class = "step-banner",
          h3("Step 1 — Load data"),
          p("Select the files used by the simulation. Required files are clearly indicated."),
          conditionalPanel(
            "input.app_mode == 'guided'",
            p("Inventory required. Other files depend on the selected options.")
          )
        ),

        fluidRow(
          box(
            width = 12, title = "Population files", status = "primary", solidHeader = TRUE,

            tags$div(
              class = "guide-card",
              h4("Individual cattle inventory", tags$span("REQUIRED", class = "required-badge")),
              tags$div(class = "file-format-essentials",
                tags$strong("Required columns: "), "herd ID and birth date (YYYY-MM-DD). One row per animal."
              ),
              tags$details(
                class = "file-format-details",
                tags$summary("View example file and formatting rules — click to expand"),
              tags$strong("Expected format:"),
              tags$table(
                class = "table table-bordered table-condensed",
                style = "margin-top:8px; margin-bottom:8px; background:#fff;",
                tags$thead(
                  tags$tr(
                    tags$th("herd_id"),
                    tags$th("birth_date"),
                    tags$th("animal_id (optional)"),
                    tags$th("herd category (optional)")
                  )
                ),
                tags$tbody(
                  tags$tr(tags$td("H001"), tags$td("2019-04-23"), tags$td("A0001"), tags$td("dairy")),
                  tags$tr(tags$td("H001"), tags$td("2018-11-02"), tags$td("A0002"), tags$td("dairy")),
                  tags$tr(tags$td("H002"), tags$td("2020-07-21"), tags$td("A0201"), tags$td("beef"))
                )
              ),
              tags$div(
                class = "plain-help",
                tags$strong("Rules: "),
                "one row = one animal; herd_id and birth_date are required; animal_id is optional but recommended for duplicate detection. An optional herd-category column can identify dairy herds for bulk-milk surveillance; only one non-empty category is allowed per herd_id. Identifiers are treated as text so leading zeros are preserved. ",
                "birth_date must use the exact format YYYY-MM-DD (e.g. 2019-04-23). Other date formats are rejected. Your column names may differ; map them below after loading the file."
              )
              ),
              fileInput("tub_file", "Select inventory file (.csv or .txt)", accept = c(".csv", ".txt"), multiple = FALSE),
              uiOutput("inventory_mapping_ui"),
              dateInput("inventory_reference_date", "Inventory reference date (required)", value = Sys.Date(), format = "dd/mm/yyyy"),
              tags$div(
                class = "plain-help",
                "This date determines cattle age and eligibility for age-restricted sampling. It is pre-filled with today's date: replace it with the actual snapshot/reference date of the uploaded inventory. Format: DD/MM/YYYY. A missing or invalid date prevents simulation."
              )
            ),

            conditionalPanel(
              "input.surveillance_program != 'serology_only' && input.dairy_identification_source == 'separate_file'",
              tags$div(
                class = "guide-card",
                h4("Dairy herds", tags$span("OPTIONAL", class = "optional-badge")),
              tags$div(class = "file-format-essentials", "One herd ID per row."),
              tags$details(
                class = "file-format-details",
                tags$summary("View example file and formatting rules — click to expand"),
              p("This file is used only when bulk-milk surveillance is enabled and dairy herds are identified using a separate file."),
              tags$strong("Expected format: one herd_id column, one row per dairy herd."),
              tags$div(
                class = "plain-help",
                "This file is used only to identify dairy herd_id values. Herd cattle, age-specific counts and cattle eligible for individual follow-up after a positive bulk-milk result always come from the required main inventory. Do not repeat individual animals in this file. Alternatively, identify dairy herds using a category column in the inventory. herd_id values are treated as text; in Excel, store them as text if leading zeros must be preserved."
              )
              ),
              fileInput(
                "dairy_herds_file",
                "Dairy-herd file (.csv, .txt, .xlsx or .xls)",
                accept = c(".csv", ".txt", ".xlsx", ".xls"), multiple = FALSE
              ),
                uiOutput("dairy_herds_mapping_ui")
              )
            ),

            tags$div(
              class = "guide-card",
              h4(
                "Cattle movements",
                conditionalPanel("input.app_mode == 'guided'", tags$span("OPTIONAL", class = "optional-badge")),
                conditionalPanel("input.app_mode == 'advanced'", tags$span("REQUIRED", class = "required-badge"))
              ),
              conditionalPanel(
                "input.app_mode == 'guided'",
                checkboxInput(
                  "guided_use_movements",
                  "Include between-herd movements",
                  value = FALSE
                )
              ),
              conditionalPanel(
                "input.app_mode == 'advanced' || input.guided_use_movements == true",
                tags$div(class = "file-format-essentials",
                  tags$strong("Required columns: "), "source herd, destination herd, year and number of cattle."
                ),
                tags$details(
                  class = "file-format-details",
                  tags$summary("View example file and formatting rules — click to expand"),
                tags$strong("Expected format:"),
                tags$table(
                  class = "table table-bordered table-condensed",
                  style = "margin-top:8px; margin-bottom:8px; background:#fff;",
                  tags$thead(
                    tags$tr(
                      tags$th("source_herd_id"),
                      tags$th("destination_herd_id"),
                      tags$th("year"),
                      tags$th("n_animals")
                    )
                  ),
                  tags$tbody(
                    tags$tr(tags$td("H001"), tags$td("H002"), tags$td("2022"), tags$td("5")),
                    tags$tr(tags$td("H003"), tags$td("H001"), tags$td("2022"), tags$td("2")),
                    tags$tr(tags$td("H002"), tags$td("H004"), tags$td("2023"), tags$td("8"))
                  )
                ),
                conditionalPanel(
                  "input.app_mode == 'guided'",
                  tags$div(
                    class = "plain-help",
                    tags$strong("Rules: "),
                    "one row = one movement record; source_herd_id and destination_herd_id identify the source and destination herds; year is an integer year; n_animals is an integer cattle count. herd_id values must exactly match the inventory. Historical movement years are sampled reproducibly across Monte Carlo repetitions and surveillance years. Only movement-mediated infection spread is added; healthy cattle movements are not explicitly represented."
                  )
                ),
                conditionalPanel(
                  "input.app_mode == 'advanced'",
                  tags$div(
                    class = "plain-help",
                    tags$strong("Rules: "),
                    "one row = one movement record; source_herd_id and destination_herd_id identify the source and destination herds; year is an integer year; n_animals is an integer cattle count. Identifiers are read as text so leading zeros are preserved. ",
                    "herd_id values must exactly match the inventory. n_animals is interpreted as an annual volume on each source–destination route and may exceed the instantaneous herd size. The engine treats this volume as successive departures with susceptible replacement at the source; healthy cattle movements are not explicitly simulated. Column names may differ and can be mapped below. When slaughterhouse surveillance is enabled, historical resampling is restricted to calendar years present in both the movement and slaughterhouse files so that the same historical year can be used for both data sources."
                  )
                )
                ),
                fileInput("movements_file", "Select movement file (.csv or .txt)", accept = c(".csv", ".txt"), multiple = FALSE),
                uiOutput("movement_mapping_ui")
              )
            ),

            tags$div(
              class = "guide-card",
              h4("Herds to exclude", tags$span("OPTIONAL", class = "optional-badge")),
              tags$div(class = "file-format-essentials", "One herd ID per row."),
              tags$details(
                class = "file-format-details",
                tags$summary("View example file and formatting rules — click to expand"),
              p("Load this file only if some herds must be excluded before simulation."),
              tags$strong("Expected format:"),
              tags$table(
                class = "table table-bordered table-condensed",
                style = "margin-top:8px; margin-bottom:8px; background:#fff; max-width:320px;",
                tags$thead(tags$tr(tags$th("herd_id"))),
                tags$tbody(
                  tags$tr(tags$td("H005")),
                  tags$tr(tags$td("H017")),
                  tags$tr(tags$td("H103"))
                )
              ),
              tags$div(
                class = "plain-help",
                "One row = one herd to remove before simulation. The column name may differ; map it to herd_id after loading."
              )
              ),
              fileInput("extension_file", "Select herd-exclusion file (.xlsx)", accept = c(".xlsx", ".xls"), multiple = FALSE),
              uiOutput("exclusion_mapping_ui"),
              conditionalPanel(
                "input.app_mode == 'advanced'",
                tags$hr(),
                checkboxInput(
                  "exclude_belgian_fattening_0151",
                  "Exclude herds with ID ending in -0151",
                  value = FALSE
                ),
                tags$div(
                  class = "plain-help",
                  "For Belgian Sanitel identifiers only."
                )
              )
            )
          )
        ),

        conditionalPanel(
          "input.app_mode == 'advanced'",
        fluidRow(
          box(
            width = 12, title = "Slaughterhouse surveillance", status = "warning", solidHeader = TRUE,
            checkboxInput("consider_slaughter", "Include slaughterhouse surveillance", value = FALSE),
            tags$div(
              class = "plain-help",
              "When enabled, the model also simulates results obtained from cattle examined at slaughter."
            ),
            conditionalPanel(
              "input.consider_slaughter == true",
              tags$div(
                class = "guide-card",
                h4("Slaughterhouse file", tags$span("REQUIRED IF ENABLED", class = "required-badge")),
                tags$div(class = "file-format-essentials", "Required: herd ID, year and examination counts; age columns depend on the selected test settings."),
                tags$details(
                  class = "file-format-details",
                  tags$summary("View example file and formatting rules — click to expand"),
                  tags$div(
                    class = "plain-help",
                    "In all cases, herd_id and Year are required. Multiple historical years may be provided for the same herd. When slaughterhouse surveillance is enabled, one historical calendar year is sampled with replacement for each Monte Carlo repetition and surveillance year from the years shared by the movement and slaughterhouse files. The same sampled calendar year is then used for the slaughterhouse records and, from surveillance year 2 onward, for the movement interval immediately preceding that surveillance round."
                  )
                ),
                fluidRow(
                  column(
                    6,
                    selectInput(
                      "slaughter_se_age_mode",
                      "Sensitivity (Se)",
                      choices = c("Global — identical at all ages" = "global",
                                  "Age-dependent" = "age"),
                      selected = "global"
                    )
                  ),
                  column(
                    6,
                    selectInput(
                      "slaughter_sp_age_mode",
                      "Specificity (Sp)",
                      choices = c("Global — identical at all ages" = "global",
                                  "Age-dependent" = "age"),
                      selected = "global"
                    )
                  )
                ),
                tags$div(
                  class = "plain-help",
                  "If Se or Sp is age-dependent, the file must provide four examined counts only: <1 year, 1–<2 years, 2–<5 years and ≥5 years. Older detailed monthly age classes are no longer used."
                ),
                tags$details(
                  class = "file-format-details",
                  tags$summary("View an example for this Se/Sp setting — click to expand"),
                  uiOutput("slaughter_format_guide_ui")
                ),
                downloadButton("download_slaughter_template", "Download slaughterhouse-file template (.xlsx)", class = "btn-default"),
                tags$div(class = "plain-help", style = "margin-top:6px;", "The downloaded template contains exactly the columns expected for the Se/Sp choices above."),
                fileInput("slaughter_file", "Select slaughterhouse file (.csv, .txt or .xlsx)", accept = c(".csv", ".txt", ".xlsx", ".xls"), multiple = FALSE),
                uiOutput("slaughter_mapping_ui")
              )
            ),
            conditionalPanel(
              "input.consider_slaughter == false",
              tags$div(
                class = "status-panel status-warn",
                tags$strong("Slaughterhouse surveillance disabled."),
                tags$br(),
                "No slaughterhouse file is required."
              )
            )
          )
        )

        ),

        fluidRow(
          box(
            width = 12, title = "File status", status = "info", solidHeader = TRUE,
            uiOutput("file_status"),
            tags$div(
              class = "plain-help",
              tags$strong("Next step: "),
              "once all required files are selected, open “2. Scenario” to define how the simulation should be run."
            )
          )
        )
      ),

      # ==============================================================
      # 2. SCÉNARIO / PARAMÈTRES
      # ==============================================================
      tabItem(
        tabName = "params",
        tags$div(
          class = "step-banner",
          h3("Step 2 — Define the scenario"),
          p("Sections 01–03 define the scientific scenario. In Advanced mode, section 04 contains execution and audit options only. Expand the relevant panels to edit their settings.")
        ),
        tags$div(
          class = "scenario-section-title",
          tags$span(class = "scenario-section-num", "01"),
          "Surveillance design"
        ),
        fluidRow(
          box(
            width = 12, title = "Surveillance programme", status = "primary", solidHeader = TRUE,
            radioButtons(
              "surveillance_program",
              NULL,
              choices = c(
                "Serology only" = "serology_only",
                "Bulk milk only" = "bulk_only",
                "Combined: bulk milk in dairy herds + serology in non-dairy herds" = "combined"
              ),
              selected = "serology_only"
            ),
            conditionalPanel(
              "input.surveillance_program == 'combined'",
              tags$div(class = "plain-help", "Dairy herds: bulk milk. Other herds: serology.")
            )
          )
        ),

        conditionalPanel(
          "input.surveillance_program != 'bulk_only'",
          fluidRow(
            box(
              width = 12, title = "Serology — herd selection and sampling", status = "info", solidHeader = TRUE, collapsible = TRUE,
              fluidRow(
                column(
                  4,
                  numericInput("group_divisor", "Number of rotation groups", value = 5, min = 1, max = 15, step = 1),
                  uiOutput("rotation_explanation_ui")
                ),
                column(
                  4,
                  radioButtons(
                    "diagnostic_pathway", "Primary serological test",
                    choices = c(
                      "Individual tests" = "individual",
                      "Sample pools" = "sample_pool"
                    ),
                    selected = "individual"
                  )
                ),
                column(
                  4,
                  h4("Sampling of eligible cattle"),
                  radioButtons(
                    "test1_sampling_mode", NULL,
                    choices = c(
                      "All eligible cattle" = "all",
                      "A percentage of eligible cattle" = "percent",
                      "Up to a fixed maximum number of cattle" = "fixed"
                    ),
                    selected = "fixed"
                  ),
                  conditionalPanel(
                    "input.test1_sampling_mode == 'percent'",
                    numericInput("test1_sample_percent", "Percentage sampled (%)", value = 20, min = 0, max = 100, step = 1),
                    tags$div(class = "plain-help", "If the percentage is > 0 and at least one animal is eligible, at least one animal is selected.")
                  ),
                  conditionalPanel(
                    "input.test1_sampling_mode == 'fixed'",
                    numericInput("test1_sample_n", "Maximum number of cattle sampled", value = 20, min = 1, max = 100000, step = 1)
                  ),
                  conditionalPanel(
                    "input.diagnostic_pathway == 'sample_pool'",
                    numericInput("sample_pool_size", "Maximum number of cattle per pool", value = 5, min = 1, max = 1000, step = 1),
                    tags$div(class = "plain-help", "The last pool may be smaller.")
                  )
                )
              )
            )
          )
        ),

        conditionalPanel(
          "input.surveillance_program != 'serology_only'",
          fluidRow(
            box(
              width = 12, title = "Bulk milk — dairy-herd selection and follow-up", status = "info", solidHeader = TRUE, collapsible = TRUE,
              fluidRow(
                column(
                  4,
                  numericInput(
                    "bulk_milk_annual_percent",
                    "Annual proportion of dairy herds in the rotation (%)",
                    value = 20, min = 0.1, max = 100, step = 0.1
                  )
                ),
                column(
                  4,
                  radioButtons(
                    "dairy_identification_source",
                    "How are dairy herds identified?",
                    choices = c(
                      "Herd category in the inventory" = "inventory_category",
                      "Upload a list of dairy herds" = "separate_file"
                    ),
                    selected = "inventory_category"
                  ),
                  conditionalPanel(
                    "input.dairy_identification_source == 'inventory_category'",
                    uiOutput("dairy_category_value_ui")
                  ),
                  conditionalPanel(
                    "input.dairy_identification_source == 'separate_file'",
                    tags$div(class = "plain-help", "Upload the dairy-herd list in Step 1 — Data.")
                  )
                ),
                column(
                  4,
                  h4("If bulk milk is positive, how many cattle receive Test 2?"),
                  radioButtons(
                    "bulk_followup_sampling_mode", NULL,
                    choices = c(
                      "All eligible cattle" = "all",
                      "A percentage of eligible cattle" = "percent",
                      "Up to a fixed number of cattle" = "fixed"
                    ),
                    selected = "all"
                  ),
                  conditionalPanel(
                    "input.bulk_followup_sampling_mode == 'percent'",
                    numericInput("bulk_followup_sample_percent", "Percentage tested at follow-up (%)", value = 100, min = 0, max = 100, step = 1)
                  ),
                  conditionalPanel(
                    "input.bulk_followup_sampling_mode == 'fixed'",
                    numericInput("bulk_followup_sample_n", "Maximum number of cattle tested at follow-up", value = 20, min = 1, max = 100000, step = 1)
                  )
                )
              )
            )
          )
        ),

        fluidRow(
          box(
            width = 12, title = "Cattle eligible for individual sampling", status = "primary", solidHeader = TRUE,
            fluidRow(
              column(6, numericInput("test_age_min_days", "Minimum age (days)", value = 1, min = 1, max = 36525, step = 1)),
              column(6,
                checkboxInput("test_age_no_max", "No upper age limit for individual testing", value = TRUE),
                conditionalPanel("!input.test_age_no_max",
                  numericInput("test_age_max_years", "Optional maximum age (years)", value = 15,
                    min = 0.01, max = 100, step = 0.5))
              )
            ),
            conditionalPanel(
              "input.surveillance_program == 'bulk_only'",
              tags$div(class = "plain-help", "This range defines cattle eligible for individual Test 2 after a positive bulk-milk result.")
            ),
            conditionalPanel(
              "input.surveillance_program == 'combined'",
              tags$div(class = "plain-help", "The same range is used for serology in non-dairy herds and for individual follow-up after a positive bulk-milk result in dairy herds.")
            )
          )
        ),

        conditionalPanel(
          "input.app_mode == 'advanced'",
          fluidRow(
            box(
              width = 12, title = "Risk filter — optional and cross-cutting", status = "primary", solidHeader = TRUE, collapsible = TRUE, collapsed = TRUE,
              checkboxInput(
                "enable_risk_filter",
                "Restrict surveillance to herds meeting a risk filter",
                value = FALSE
              ),
              tags$div(
                class = "plain-help",
                "The risk filter restricts active surveillance only: individual serology, pooled serology and bulk-milk testing are performed only in herds that meet the selected risk criteria. At baseline (state 0, immediately before the first surveillance round), herd size comes from the uploaded population file and movement-based criteria are calculated from the sampled historical movement year."
              ),
              conditionalPanel(
                "input.enable_risk_filter == true",
                conditionalPanel(
                  "input.surveillance_program == 'serology_only'",
                  tags$div(class = "status-panel status-info", "The filter applies to herds in the serology group scheduled that year.")
                ),
                conditionalPanel(
                  "input.surveillance_program == 'bulk_only'",
                  tags$div(class = "status-panel status-info", "The filter applies to dairy herds scheduled for bulk-milk testing that year.")
                ),
                conditionalPanel(
                  "input.surveillance_program == 'combined'",
                  tags$div(class = "status-panel status-info", "The same filter applies to both branches: dairy herds scheduled for bulk-milk testing and non-dairy herds in the annual serology group.")
                ),
                radioButtons(
                  "risk_logic", "Combine selected criteria",
                  choices = c(
                    "All selected criteria must be met (AND)" = "and",
                    "At least one selected criterion is sufficient (OR)" = "or"
                  ),
                  selected = "and"
                ),
                checkboxInput("risk_use_herd_size", "Herd size", value = TRUE),
                conditionalPanel(
                  "input.risk_use_herd_size == true",
                  fluidRow(
                    column(6, numericInput("risk_herd_size_min", "Minimum herd size", value = 0, min = 0, max = 1000000, step = 1)),
                    column(6, numericInput("risk_herd_size_max", "Maximum herd size", value = 1000000, min = 0, max = 1000000, step = 1))
                  )
                ),
                checkboxInput("risk_use_animals_received", "Number of cattle received", value = FALSE),
                conditionalPanel(
                  "input.risk_use_animals_received == true",
                  numericInput("risk_animals_received_min", "Minimum cattle received", value = 1, min = 0, max = 10000000, step = 1)
                ),
                checkboxInput("risk_use_inbound_movements", "Number of incoming movement records", value = FALSE),
                conditionalPanel(
                  "input.risk_use_inbound_movements == true",
                  numericInput("risk_inbound_movements_min", "Minimum incoming records", value = 1, min = 0, max = 1000000, step = 1)
                ),
                checkboxInput("risk_use_supplier_herds", "Number of distinct supplier herds", value = FALSE),
                conditionalPanel(
                  "input.risk_use_supplier_herds == true",
                  numericInput("risk_supplier_herds_min", "Minimum supplier herds", value = 1, min = 0, max = 1000000, step = 1)
                ),
                tags$div(
                  class = "plain-help",
                  "At baseline (state 0, immediately before the first surveillance round), movement-based risk criteria are calculated from the uploaded historical movement file using the historical year sampled for that repetition. These baseline movement data are used only for risk classification and do not transmit infection before surveillance. From year 2 onward, movement-based criteria use the simulated movement interval immediately preceding surveillance."
                )
              )
            )
          )
        ),

        tags$div(
          class = "scenario-section-title",
          tags$span(class = "scenario-section-num", "02"),
          "Simulation settings"
        ),
        fluidRow(
          box(
            width = 12, title = "Diagnostic programme structure", status = "primary", solidHeader = TRUE,
            conditionalPanel(
              "(input.surveillance_program != 'bulk_only') && input.diagnostic_pathway == 'individual'",
              radioButtons(
                "test_strategy",
                "How are the two individual tests combined?",
                choices = c(
                  "Series — Test 2 only when Test 1 is positive" = "series",
                  "Parallel — Test 1 and Test 2 on the same sample" = "parallel"
                ),
                selected = "series"
              )
            ),
            conditionalPanel(
              "(input.surveillance_program != 'bulk_only') && input.diagnostic_pathway == 'sample_pool'",
              tags$div(
                class = "status-panel status-info",
                tags$strong("Sample-pool pathway: "),
                "selected cattle are allocated to pools. Test 1 is performed on each pool. If a pool is positive, only cattle belonging to that pool receive individual Test 2."
              )
            ),
            conditionalPanel(
              "input.surveillance_program == 'bulk_only'",
              tags$div(
                class = "status-panel status-info",
                tags$strong("Bulk-milk surveillance: "),
                "bulk-milk-only mode: no conventional serum testing is performed."
              )
            ),
            conditionalPanel(
              "input.surveillance_program == 'combined'",
              tags$div(
                class = "status-panel status-info",
                tags$strong("Bulk-milk surveillance: "),
                "combined mode: dairy herds follow the bulk-milk rotation; conventional serum testing is restricted to non-dairy herds."
              )
            )
          )
        ),

        fluidRow(
          box(
            width = 12, title = "Core simulation settings", status = "success", solidHeader = TRUE,
            fluidRow(
              column(
                4,
                numericInput("n_years", "Number of years to simulate", value = 10, min = 1, max = 30, step = 1),
                tags$div(class = "plain-help", "The simulation runs this number of surveillance years sequentially.")
              ),
              column(
                4,
                numericInput("n_rep", "Number of Monte Carlo repetitions", value = 10, min = 1, max = 10000, step = 1),
                tags$div(class = "plain-help", "Ten repetitions are suitable for exploration only. Increase the number for final analyses and verify that conclusions are stable.")
              ),
              column(
                4,
                conditionalPanel(
                  "input.app_mode == 'guided'",
                  numericInput("g_master_seed", "Random seed (reproducibility)", value = 123456, min = 1, max = 2000000000, step = 1),
                  tags$div(class = "plain-help", "The seed fixes the pseudo-random sequence. Monte Carlo events remain stochastic, but the same data, fixed parameters and seed are reproducible.")
                ),
                conditionalPanel(
                  "input.app_mode == 'advanced'",
                  numericInput("master_seed", "Random seed", value = 123456, min = 1, max = 2000000000, step = 1)
                )
              )
            )
          )
        ),

        tags$div(
          class = "scenario-section-title",
          tags$span(class = "scenario-section-num", "03"),
          "Scientific assumptions"
        ),
        conditionalPanel(
          "input.app_mode == 'guided'",
          fluidRow(
            box(
              width = 12, title = "Fixed epidemiological assumptions", status = "primary", solidHeader = TRUE,
              fluidRow(
                column(4, numericInput("g_herd_prev_pct", "Infected herds at baseline (%)", value = 0.075, min = 0, max = 100, step = 0.001)),
                column(4, numericInput("g_within_prev_pct", "Within-herd prevalence in infected herds (%)", value = 8, min = 0.000001, max = 100, step = 0.1)),
                column(4, numericInput("g_wh_growth_pct", "Annual within-herd progression rate (%)", value = 5, min = 0, max = 100, step = 0.1))
              )
            )
          ),
          fluidRow(
            box(
              width = 12, title = "Fixed diagnostic performance", status = "warning", solidHeader = TRUE,
              conditionalPanel(
                "input.surveillance_program != 'bulk_only' && input.diagnostic_pathway == 'individual'",
                h4("Primary individual Test 1"),
                fluidRow(
                  column(6, numericInput("g_test1_sens_pct", "Sensitivity (%)", value = 65.4, min = 0, max = 100, step = 0.1)),
                  column(6, numericInput("g_test1_spec_pct", "Specificity (%)", value = 99.82, min = 0, max = 100, step = 0.01))
                )
              ),
              conditionalPanel(
                "input.surveillance_program != 'bulk_only' && input.diagnostic_pathway == 'sample_pool'",
                h4("Primary pool test"),
                tags$div(
                  class = "guided-required",
                  tags$strong("Protocol-specific values required. "),
                  "Pool-test performance is not derived from individual-test performance. Enter validated or explicitly assumed fixed Se/Sp values before running."
                ),
                fluidRow(
                  column(6, textInput("g_pool_sens_pct", "Pool-test sensitivity (%)", value = "", placeholder = "e.g. 85")),
                  column(6, textInput("g_pool_spec_pct", "Pool-test specificity (%)", value = "", placeholder = "e.g. 99.5"))
                )
              ),
              conditionalPanel(
                "input.surveillance_program != 'serology_only'",
                h4("Bulk-milk test"),
                tags$div(
                  class = "guided-required",
                  tags$strong("Protocol-specific values required. "),
                  "Bulk-milk sensitivity and specificity are herd-level test characteristics and must be entered explicitly."
                ),
                fluidRow(
                  column(6, textInput("g_bulk_sens_pct", "Bulk-milk sensitivity (%)", value = "", placeholder = "e.g. 75")),
                  column(6, textInput("g_bulk_spec_pct", "Bulk-milk specificity (%)", value = "", placeholder = "e.g. 99"))
                )
              ),
              h4("Individual Test 2 / follow-up"),
              fluidRow(
                column(6, numericInput("g_test2_sens_pct", "Sensitivity (%)", value = 40.5, min = 0, max = 100, step = 0.1)),
                column(6, numericInput("g_test2_spec_pct", "Specificity (%)", value = 99, min = 0, max = 100, step = 0.01))
              )
            )
          ),
          fluidRow(
            box(
              width = 12, title = "Surveillance costs", status = "success", solidHeader = TRUE, collapsible = TRUE,
              selectInput("g_currency_choice", "Cost currency", choices = CURRENCY_CHOICES, selected = "EUR"),
              tags$div(class = "plain-help", "All values are deterministic and must use the same currency. Leave them at zero if the current analysis is epidemiological only."),
              conditionalPanel(
                "input.surveillance_program != 'bulk_only'",
                numericInput("g_cost_test1", "Cost per primary conventional-testing unit", value = 0, min = 0, step = 0.01)
              ),
              conditionalPanel(
                "input.surveillance_program != 'serology_only'",
                numericInput("g_cost_bulk_milk", "Cost per bulk-milk test", value = 0, min = 0, step = 0.01)
              ),
              numericInput("g_cost_test2", "Cost per individual Test 2", value = 0, min = 0, step = 0.01),
              numericInput("g_cost_vet_transport", "Veterinary travel cost per sampling visit", value = 0, min = 0, step = 0.01),
              numericInput("g_cost_sample_collection", "Sampling cost per sampled animal", value = 0, min = 0, step = 0.01),
              numericInput("g_cost_bovine_slaughtered", "Cost/value per animal culled following diagnostic surveillance", value = 0, min = 0, step = 1)
            )
          )
        ),

        conditionalPanel(
          "input.app_mode == 'advanced'",
          tags$div(
          class = "advanced-wrapper",

          fluidRow(
            box(
              width = 12, title = "Initial infection and progression", status = "primary", solidHeader = TRUE, collapsible = TRUE,
              fluidRow(
                column(
                  6,
                  h4("Proportion of herds infected at baseline"),
                  selectInput("herd_prev_dist", "Distribution", choices = c("Deterministic" = "fixe", "BetaPERT" = "betapert", "Triangular" = "triangulaire", "Uniform" = "uniforme", "Beta" = "beta"), selected = "betapert"),
                  uiOutput("herd_prev_params_ui"),
                  tags$hr(),
                  h4("Proportion of cattle infected within an infected herd"),
                  selectInput("within_prev_dist", "Distribution", choices = c("Deterministic" = "fixe", "BetaPERT" = "betapert", "Triangular" = "triangulaire", "Uniform" = "uniforme", "Beta" = "beta"), selected = "betapert"),
                  uiOutput("within_prev_params_ui")
                ),
                column(
                  6,
                  h4("Annual progression within an infected herd"),
                  selectInput("wh_growth_dist", "Distribution", choices = c("Deterministic" = "fixe", "Triangular" = "triangulaire", "Uniform" = "uniforme", "BetaPERT" = "betapert"), selected = "triangulaire"),
                  uiOutput("wh_growth_params_ui")
                )
              )
            )
          ),


          fluidRow(
            box(
              width = 4, title = "Primary test", status = "warning", solidHeader = TRUE, collapsible = TRUE,
              conditionalPanel(
                "(input.surveillance_program != 'bulk_only') && input.diagnostic_pathway == 'individual'",
                tags$div(class = "plain-help", tags$strong("Unit: "), "individual animal."),
                selectInput("sens_test1_dist", "Sensitivity distribution", choices = c("Deterministic" = "fixe", "Uniform" = "uniforme", "Beta" = "beta", "Triangular" = "triangulaire"), selected = "uniforme"),
                uiOutput("sens_test1_params_ui"),
                tags$hr(),
                selectInput("spec_test1_dist", "Specificity distribution", choices = c("Deterministic" = "fixe", "Uniform" = "uniforme", "Beta" = "beta", "Triangular" = "triangulaire"), selected = "uniforme"),
                uiOutput("spec_test1_params_ui")
              ),
              conditionalPanel(
                "input.surveillance_program == 'bulk_only'",
                tags$div(class = "status-panel status-info", "Not used in this scenario: bulk-milk-only mode disables conventional serum testing.")
              ),
              conditionalPanel(
                "(input.surveillance_program != 'bulk_only') && input.diagnostic_pathway == 'sample_pool'",
                tags$div(class = "plain-help", tags$strong("Unit: "), "one sample pool. The entered Se/Sp must correspond to the pooling protocol and selected pool size."),
                tags$div(class = "plain-help", "In this version, the same pool Se/Sp is applied to the last pool even when it is smaller than the maximum pool size."),
                tags$div(class = "status-panel status-warn", tags$strong("Scenario input required: "), "pool-test performance must come from validation data or assumptions specific to the protocol being studied; it is not derived from individual-test performance."),
                selectInput("pool_sens_dist", "Pool-test sensitivity distribution", choices = c("Deterministic" = "fixe", "Uniform" = "uniforme", "Beta" = "beta", "Triangular" = "triangulaire"), selected = "uniforme"),
                uiOutput("pool_sens_params_ui"),
                tags$hr(),
                selectInput("pool_spec_dist", "Pool-test specificity distribution", choices = c("Deterministic" = "fixe", "Uniform" = "uniforme", "Beta" = "beta", "Triangular" = "triangulaire"), selected = "uniforme"),
                uiOutput("pool_spec_params_ui")
              )
            ),

            box(
              width = 4, title = "Individual Test 2", status = "warning", solidHeader = TRUE, collapsible = TRUE,
              selectInput("sens_test2_dist", "Sensitivity distribution", choices = c("Deterministic" = "fixe", "Uniform" = "uniforme", "Beta" = "beta", "Triangular" = "triangulaire"), selected = "uniforme"),
              uiOutput("sens_test2_params_ui"),
              tags$hr(),
              selectInput("spec_test2_dist", "Specificity distribution", choices = c("Deterministic" = "fixe", "Uniform" = "uniforme", "Beta" = "beta", "Triangular" = "triangulaire"), selected = "uniforme"),
              uiOutput("spec_test2_params_ui")
            ),

            box(
              width = 4, title = "Surveillance costs", status = "success", solidHeader = TRUE, collapsible = TRUE, collapsed = TRUE,
              selectInput("currency_choice", "Cost currency", choices = CURRENCY_CHOICES, selected = "EUR"),
              tags$div(class = "plain-help", "All entered amounts must use the same currency. The application does not perform currency conversion."),
              conditionalPanel(
                "input.surveillance_program != 'bulk_only'",
                numericInput("cost_test1", "Cost per primary conventional-testing unit", value = 0, min = 0, step = 0.01),
                tags$div(class = "plain-help", "Billing unit: one animal for individual testing, one pool for pooled testing.")
              ),
              conditionalPanel(
                "input.surveillance_program != 'serology_only'",
                numericInput("cost_bulk_milk", "Cost per bulk-milk test", value = 0, min = 0, step = 0.01)
              ),
              numericInput("cost_test2", "Cost per individual Test 2", value = 0, min = 0, step = 0.01),
              tags$hr(),
              numericInput(
                "cost_vet_transport",
                "Veterinary travel cost per sampling visit",
                value = 0, min = 0, step = 0.01
              ),
              numericInput(
                "cost_sample_collection",
                "Sampling cost per sampled animal",
                value = 0, min = 0, step = 0.01
              ),
              tags$div(
                class = "plain-help",
                "One visit is counted for primary serological sampling or individual follow-up after a positive bulk-milk result. Conventional Test 2 reuses the individual sample already collected and therefore adds no additional travel or sampling cost."
              ),
              uiOutput("currency_selected_ui"),
              h4("Individual value of a slaughtered animal"),
              selectInput("cost_bovine_slaughtered_dist", "Individual-cost model", choices = c("Deterministic value per animal" = "fixe", "Normal distribution truncated at 0 — independent draw per animal" = "normal_pos"), selected = "fixe"),
              uiOutput("cost_bovine_slaughtered_params_ui"),
              selectInput(
                "cost_summary_stat", "Cost-chart display",
                choices = c("Median" = "median", "Mean" = "mean", "Median + interquartile range" = "iqr", "Mean + minimum/maximum" = "minmax"),
                selected = "iqr"
              )
            )
          ),

          conditionalPanel(
            "input.surveillance_program != 'serology_only'",
            fluidRow(
              box(
                width = 12, title = "Bulk-milk diagnostic performance", status = "warning", solidHeader = TRUE, collapsible = TRUE, collapsed = TRUE,
                tags$div(class = "plain-help", "Sensitivity and specificity are defined at bulk-milk/herd level, not at individual-animal level."),
                fluidRow(
                  column(
                    6,
                    selectInput("bulk_milk_sens_dist", "Bulk-milk sensitivity distribution", choices = c("Deterministic" = "fixe", "Uniform" = "uniforme", "Beta" = "beta", "Triangular" = "triangulaire"), selected = "uniforme"),
                    uiOutput("bulk_milk_sens_params_ui")
                  ),
                  column(
                    6,
                    selectInput("bulk_milk_spec_dist", "Bulk-milk specificity distribution", choices = c("Deterministic" = "fixe", "Uniform" = "uniforme", "Beta" = "beta", "Triangular" = "triangulaire"), selected = "uniforme"),
                    uiOutput("bulk_milk_spec_params_ui")
                  )
                )
              )
            )
          ),

          conditionalPanel(
            "input.consider_slaughter == true",
            box(
              width = 12, title = "Slaughterhouse diagnostic performance", status = "warning", solidHeader = TRUE, collapsible = TRUE, collapsed = TRUE,
              tags$div(
                class = "plain-help",
                "Sensitivity and specificity can independently be global or age-dependent. This choice also determines the slaughterhouse-file format."
              ),
              uiOutput("slaughter_perf_mode_summary_ui"),
              fluidRow(
                column(
                  6,
                  h4("Sensitivity"),
                  selectInput(
                    "slaughter_sens_dist", "Distribution",
                    choices = c("Deterministic" = "fixe", "Uniform" = "uniforme", "Beta" = "beta", "Triangular" = "triangulaire"),
                    selected = "uniforme"
                  ),
                  conditionalPanel("input.slaughter_se_age_mode == 'global'", uiOutput("slaughter_sens_params_ui"))
                ),
                column(
                  6,
                  h4("Specificity"),
                  selectInput(
                    "slaughter_spec_dist", "Distribution",
                    choices = c("Deterministic" = "fixe", "Uniform" = "uniforme", "Beta" = "beta", "Triangular" = "triangulaire"),
                    selected = "uniforme"
                  ),
                  conditionalPanel("input.slaughter_sp_age_mode == 'global'", uiOutput("slaughter_spec_params_ui"))
                )
              ),
              conditionalPanel(
                "input.slaughter_se_age_mode == 'age' || input.slaughter_sp_age_mode == 'age'",
                h4("Performance by age class — advanced option"),
                tags$div(
                  class = "plain-help",
                  "Only performance measures selected as age-dependent are entered for the four age groups. A measure selected as global keeps one parameter set."
                ),
                uiOutput("slaughter_age_perf_ui")
              ),
              tags$hr(),
              selectInput(
                "slaughter_summary_stat",
                "Slaughterhouse-chart display",
                choices = c(
                  "Median" = "median",
                  "Mean" = "mean",
                  "Median + interquartile range" = "iqr",
                  "Mean + minimum/maximum" = "minmax"
                ),
                selected = "iqr"
              ),
              tags$div(
                class = "plain-help",
                "For each Monte Carlo repetition and year, a global performance value is drawn once and reused across all ages. Age-dependent performance is drawn separately in each of the four age groups."
              )
            )
          ),

          fluidRow(
            box(
              width = 12, title = "Sanitary depopulation and repopulation", status = "primary", solidHeader = TRUE, collapsible = TRUE, collapsed = TRUE,
              checkboxInput(
                "enable_repopulation",
                "Repopulate depopulated herds after confirmation",
                value = TRUE
              ),
              conditionalPanel(
                "input.enable_repopulation == true",
                numericInput(
                  "repopulation_delay_years",
                  "Delay before repopulation (years)",
                  value = 1, min = 1, max = 50, step = 1
                ),
                tags$div(
                  class = "plain-help",
                  "After this delay, the same herd_id re-enters the population completely uninfected. It retains its herd size, rotation group and reference demographic profile for the return year."
                )
              )
            )
          )
          )
        ),

        conditionalPanel(
          "input.app_mode == 'advanced'",
          tags$div(
            class = "scenario-section-title",
            tags$span(class = "scenario-section-num", "04"),
            "Technical settings & reproducibility"
          ),
          tags$div(
            class = "advanced-wrapper",
            fluidRow(
              box(
                width = 12, title = "Execution resources", status = "info", solidHeader = TRUE, collapsible = TRUE, collapsed = TRUE,
                numericInput(
                  "rep_workers", "Parallel repetition workers",
                  value = BOVINE_REP_WORKERS_DEFAULT, min = 1,
                  max = BOVINE_REP_WORKERS_LIMIT, step = 1
                ),
                tags$div(
                  class = "plain-help",
                  paste0(
                    "Runtime-only setting; it does not change random seeds or scientific results. ",
                    "This deployment allows up to ", BOVINE_REP_WORKERS_LIMIT,
                    " worker(s). Parallel execution is used only for sufficiently large runs and on non-Windows systems."
                  )
                )
              )
            ),
            fluidRow(
              box(
                width = 12, title = "Audit logs and performance profiling", status = "info", solidHeader = TRUE, collapsible = TRUE, collapsed = TRUE,
                checkboxInput(
                  "keep_detailed_selection_log",
                  "Keep detailed herd × year log (slower)",
                  value = FALSE
                ),
                tags$div(
                  class = "plain-help",
                  "Leave this option disabled for routine simulations. Essential checks remain active; the detailed log is useful only for herd-by-herd selection audits. It is intentionally blocked above 1,000 repetitions."
                ),
                checkboxInput(
                  "collect_timing_profile",
                  "Collect detailed timing profile",
                  value = FALSE
                ),
                tags$div(
                  class = "plain-help",
                  "Enable this only for short profiling runs. It does not affect scientific results and is intentionally blocked above 1,000 repetitions."
                ),
                tags$div(
                  class = "plain-help",
                  "For large runs, the detailed Se/Sp audit table is retained for the first 1,000 repetitions only. All repetitions still use their own reproducible annual surveillance-campaign performance draws; each draw is shared by all corresponding tested units within that repetition-year. Only the audit table is capped to protect RAM and Excel export size."
                ),
                tags$div(
                  class = "plain-help",
                  "The seed controls the pseudo-random sequence. With the same data, parameters and seed, the model is designed to reproduce the same simulation exactly."
                )
              )
            )
          )
        ),

        fluidRow(
          box(
            width = 12, status = "info", solidHeader = FALSE,
            uiOutput("readiness_ui"),
            fluidRow(
              column(
                7,
                tags$div(
                  class = "run-action",
                  actionButton("run", "Run simulation", icon = icon("play"), class = "btn-primary run-button")
                ),
                tags$div(style = "margin-top:14px; text-align:center;", strong(textOutput("run_status")))
              ),
              column(
                5,
                conditionalPanel(
                  "input.app_mode == 'advanced'",
                  tags$div(
                    style = "background:#fff8eb; border:1px solid #e4c69b; border-left:4px solid #c77f24; border-radius:6px; padding:12px 14px; margin:10px 0;",
                    tags$details(
                      tags$summary(style = "font-weight:700; color:#815119; cursor:pointer;", "Review scientific assumptions"),
                      tags$div(style = "padding-top:10px; max-height:320px; overflow-y:auto;", uiOutput("scientific_assumptions_summary_ui"))
                    )
                  )
                )
              )
            )
          )
        )
      ),

      # ==============================================================
      # 3. RÉSULTATS
      # ==============================================================
      tabItem(
        tabName = "results",
        tags$div(
          class = "step-banner",
          h3("Step 3 — Results")
        ),

        uiOutput("results_kpi_ui"),

        conditionalPanel(
          "input.app_mode == 'guided'",
          fluidRow(
            box(
              width = 12, title = "Essential charts", status = "primary", solidHeader = TRUE,
              tabsetPanel(
                tabPanel("Infected herds", plotOutput("guided_plot_pos_herds", height = 430)),
                tabPanel(
                  "Expected herd sensitivity (HSe)",
                  tags$div(class = "plain-help",
                    "Probability that the surveillance programme detects an infected herd in each year."),
                  plotOutput("guided_plot_hse_expected", height = 450)
                ),
                tabPanel(
                  "Simulated herd detection (realised HSe)",
                  tags$div(class = "plain-help",
                    "Percentage of infected herds actually detected in each simulated year."),
                  plotOutput("guided_plot_hse", height = 450)
                ),
                tabPanel(
                  "Total cost",
                  tags$div(
                    class = "plain-help",
                    "If all Simplified-mode unit costs were left at zero, this chart will remain at zero and should not be interpreted as an economic comparison."
                  ),
                  plotOutput("guided_plot_cost_total", height = 430)
                )
              )
            )
          ),
          fluidRow(
            box(
              width = 12, title = "Annual summary", status = "info", solidHeader = TRUE,
              DTOutput("guided_annual_outputs_table"),
              tags$div(
                class = "plain-help",
                "This table intentionally shows only the operational and epidemiological indicators needed for the Simplified scenario."
              )
            )
          )
        ),

        conditionalPanel(
          "input.app_mode == 'advanced'",

        fluidRow(
          box(
            width = 12, title = "Charts", status = "primary", solidHeader = TRUE,
            tabsetPanel(
              tabPanel(
                "Epidemiology",
                tags$div(
                  class = "plain-help",
                  "The model time step is annual. State charts distinguish the initial state, the beginning of successive years and the final state immediately after the last surveillance round. The final state is not presented as an additional year because no growth, ageing or movement is simulated after the last surveillance round."
                ),
                tabsetPanel(
                  tabPanel("Infected herds", plotOutput("plot_pos_herds", height = 430)),
                  tabPanel("Infected cattle", plotOutput("plot_pos_anim", height = 430)),
                  tabPanel("New herds infected through importation", plotOutput("plot_new_import", height = 430)),
                  tabPanel("Infected cattle transported", plotOutput("plot_transport_anim", height = 430)),
                  tabPanel("Median + IQR view", plotOutput("plot_iqr", height = 430))
                )
              ),

              tabPanel(
                "Diagnostic tests",
                uiOutput("diagnostic_strategy_scheme_ui"),
                tags$div(
                  class = "plot-note",
                  tags$strong("Time scale: the horizontal axis of each chart corresponds to the surveillance year. "),
                  tags$br(),
                  tags$strong("At animal level: TP = truly infected animal with a positive result; FP = non-infected animal with a positive result. "),
                  tags$br(),
                  tags$strong("At herd level: "),
                  "a true-positive herd is a truly infected herd with a positive result for the diagnostic pathway considered. This does not necessarily mean that an animal-level TP was observed. Confirmed infection requires at least one animal-level TP because confirmation is assumed perfect. ",
                  tags$br(),
                  "Boxplots summarise each indicator separately. The identity positives = TP + FP holds within each repetition, but the median number of positives is not necessarily equal to median TP + median FP."
                ),
                uiOutput("diagnostic_plot_tabs_ui")
              ),

              tabPanel(
                "Slaughterhouse", value = "slaughter_plot_tab",
                conditionalPanel(
                  "input.consider_slaughter == true",
                  tags$div(
                    class = "plot-note",
                    tags$strong("How to read this chart: "),
                    "The horizontal axis represents surveillance year. The four charts show absolute counts. Each chart uses its own vertical scale, so a visually steep change in examined cattle may correspond to a small relative change."
                  ),
                  plotOutput("plot_slaughter_detection", height = 540)
                )
              ),

              tabPanel(
                "Costs",
                tags$div(class = "plain-help", "Modelled costs are calculated by surveillance year from explicitly parameterised components: primary conventional tests (individual cattle or pools), bulk-milk tests, individual Test 2, veterinary travel for sampling visits, individual sample collection and surveillance-related culling. Cattle examined at the slaughterhouse have zero direct surveillance cost. When depopulation is triggered through a true slaughterhouse detection, cattle already routinely slaughtered from that herd/year are excluded from the culling cost; diagnostic-only depopulations do not receive this slaughterhouse exclusion. Conventional Test 2 reuses the existing sample; individual follow-up after a positive bulk-milk result generates a new visit and new samples. Reference-laboratory confirmation and slaughterhouse operating costs are not included unless incorporated into entered unit costs. In multi-panel charts, the horizontal axis is surveillance year."),
                tabsetPanel(
                  tabPanel("Total modelled cost", plotOutput("plot_cost_total", height = 430)),
                  tabPanel("Cost breakdown", plotOutput("plot_cost_breakdown", height = 1040))
                )
              )
            )
          )
        ),

        # Detailed numerical data are still computed and available for scientific audit,
        # but the redundant Key numerical results panel is not shown here.
        ),

        conditionalPanel(
          "input.app_mode == 'guided'",
          fluidRow(
            box(
              width = 12, title = "Download Simplified results", status = "success", solidHeader = TRUE,
              p("The Simplified export contains only the concise epidemiological, diagnostic and cost results shown in Simplified mode."),
              tags$div(
                class = "download-row",
                downloadButton("download_guided_csv", "Simplified annual summary (.csv)", class = "btn-primary")
              )
            )
          )
        ),
        conditionalPanel(
          "input.app_mode == 'advanced'",
          fluidRow(
            box(
              width = 12, title = "Download results", status = "success", solidHeader = TRUE,
              p("Scientific summary: 11 readable sheets with annual indicators, demographics, checks, costs and performance. Complete archive: all original detailed worksheets, including per-repetition results."),
              tags$div(
                class = "download-row",
                downloadButton("download_summary_xlsx", "Scientific summary (.xlsx)", class = "btn-primary"),
                downloadButton("download_xlsx", "Complete scientific archive (.xlsx)", class = "btn-default"),
                downloadButton("download_csv", "Annual raw summary (.csv)", class = "btn-default")
              )
            )
          )
        )
      ),

      # ==============================================================
      # 4. STRATEGY COMPARISON
      # ==============================================================
      tabItem(
        tabName = "optimization",
        tags$div(
          class = "step-banner",
          h3("Step 4 — Compare surveillance strategies"),
          p("Compare surveillance strategies by their costs, infection burden and herd detection sensitivity (HSe).")
        ),
        fluidRow(
          box(
            width = 12, title = "Current scenario", status = "info", solidHeader = TRUE,
            tags$div(
              class = "plain-help",
              tags$strong("What is the current scenario? "),
              "It is the last scenario defined and successfully run in Step 2. Parameters that you do not choose to vary below remain exactly as in that scenario. The current scenario is not assumed to be scientifically optimal; it is only a reference point and a source of fixed input values."
            ),
            uiOutput("optimization_current_scenario_ui")
          )
        ),
        fluidRow(
          box(
            width = 5, title = "Parameters to explore", status = "primary", solidHeader = TRUE,
            numericInput("opt_n_rep", "Number of simulation repetitions per strategy", value = 10, min = 1, max = 10000, step = 1),
            tags$div(
              class = "plain-help",
              "Each distinct combination is simulated only once. Ten repetitions are intended for exploration only; increase the number for final decisions and check that the strategy ranking is stable. Static data preparation is reused."
            ),
            conditionalPanel(
              "input.surveillance_program != 'bulk_only'",
              checkboxInput("opt_vary_group_divisor", "Vary: Number of rotation groups", value = TRUE),
              conditionalPanel(
                "input.opt_vary_group_divisor == true",
                textInput("opt_group_divisors", "Number of rotation groups — values to compare", value = "2,5"),
                tags$div(class = "plain-help", "Use the same parameter as in Step 2. Enter values separated by commas, for example: 1,2,3,5. With 1 group, all eligible herds are scheduled each year; with 5 groups, one of five groups is scheduled each year.")
              ),
              checkboxInput("opt_vary_sample_size", "Vary: Maximum cattle sampled per selected conventional-testing herd", value = TRUE),
              conditionalPanel(
                "input.opt_vary_sample_size == true",
                textInput("opt_sample_sizes", "Maximum cattle sampled per selected conventional-testing herd — values to compare", value = "20,40"),
                tags$div(class = "plain-help", "Each value is a requested fixed maximum per selected conventional-testing herd. The effective sample is min(requested size, number of age-eligible cattle), so two requested sizes can become equivalent in small herds. Dairy herds under bulk-milk surveillance are not affected by this parameter.")
              ),
              conditionalPanel(
                "input.diagnostic_pathway == 'sample_pool'",
                checkboxInput("opt_vary_pool_size", "Vary: Maximum number of cattle per pool", value = FALSE),
                conditionalPanel(
                  "input.opt_vary_pool_size == true",
                  textInput("opt_pool_sizes", "Maximum number of cattle per pool — values to compare", value = "5,10"),
                  tags$div(class = "plain-help", "This is the same pool-size parameter as in Step 2. It changes only the maximum number of cattle per pool; the total number of cattle sampled is controlled separately above.")
                )
              )
            ),
            conditionalPanel(
              "input.surveillance_program != 'serology_only'",
              checkboxInput("opt_vary_bulk_percent", "Vary: Annual proportion of dairy herds in the rotation (%)", value = FALSE),
              conditionalPanel(
                "input.opt_vary_bulk_percent == true",
                textInput("opt_bulk_percents", "Annual proportion of dairy herds in the rotation (%) — values to compare", value = "20,50"),
                tags$div(class = "plain-help", "Use the same parameter as in Step 2. Example: 10,20,40. This is the target rotation proportion in the fixed dairy-herd schedule before application of any active risk filter and before accounting for temporarily inactive depopulated herds; the number actually tested can therefore be lower. Other bulk-milk surveillance settings remain unchanged.")
              ),
              checkboxInput("opt_vary_bulk_followup_size", "Vary: Maximum cattle tested at bulk-milk follow-up", value = FALSE),
              conditionalPanel(
                "input.opt_vary_bulk_followup_size == true",
                textInput("opt_bulk_followup_sizes", "Maximum cattle tested at bulk-milk follow-up — values to compare", value = "20,40"),
                tags$div(class = "plain-help", "Use the same follow-up parameter as in Step 2. Each value is a requested fixed maximum after a positive bulk-milk result. The effective follow-up is min(requested maximum, number of age-eligible cattle). If not selected, the current scenario follow-up mode is retained.")
              )
            ),
            checkboxInput("opt_include_baseline", "Show the current scenario as a reference point", value = TRUE),
            uiOutput("optimization_candidate_count_ui"),
            actionButton("run_optimization", "Evaluate strategies", icon = icon("play"), class = "btn-primary"),
            tags$div(
              class = "plain-help",
              "To control computation time, up to 24 candidate combinations can be requested at once. Identical combinations are automatically deduplicated. If an explored combination is identical to the current scenario and uses the same number of repetitions, its existing result is reused rather than simulated again."
            )
          ),
          box(
            width = 7, title = "Decision questions", status = "success", solidHeader = TRUE,
            textInput("opt_budget_max", "Maximum mean cumulative cost over the full simulated horizon — optional", value = ""),
            textInput("opt_target_infected_herd_years", "Maximum mean infected herd-years per repetition — optional", value = ""),
            tags$div(
              class = "plain-help",
              "These two optional decision constraints are applied after strategy evaluation. The budget threshold is compared with mean cumulative cost over the full simulated horizon. The infected-herd-year target is compared with mean infected herd-years per repetition; lower values indicate less infection burden. Changing either field does not rerun the simulation."
            )
          )
        ),
        # Results are deliberately hidden until an evaluation has completed.
        conditionalPanel(
          condition = "output.optimization_display_ready == 'ready'",
        fluidRow(
          box(
            width = 12, title = "Cost–effectiveness trade-offs", status = "info", solidHeader = TRUE,
            tags$p("The knee point is an indicative compromise among evaluated strategies, not a universally optimal surveillance policy."),
            uiOutput("optimization_summary_ui")
          )
        ),
        fluidRow(
          box(
            width = 12, title = "Cost and infection burden", status = "primary", solidHeader = TRUE,
            plotOutput("optimization_pareto_plot", height = 610),
            tags$p(class = "plain-help",
              "Each point is one strategy. Lower cost and fewer infected herd-years are preferable. " ,
              "One infected herd recorded at one annual surveillance state contributes one infected herd-year. " ,
              "The vertical axis shows the mean cumulative burden per Monte Carlo repetition. " ,
              "Lines join non-dominated strategies; the orange star marks an indicative knee point. " ,
              "Bars show P25–P75 (the middle 50% of simulated outcomes, not confidence intervals)."
            ),
            uiOutput("optimization_precision_note"),
            tags$h4("Strategy key and main results"),
            tags$p(class = "plain-help", "S1, S2, etc. match the numbered points on the chart. 'Current' is a reference only and is not used to select the Pareto frontier."),
            tableOutput("optimization_scenario_key_table"),
            tags$div(
              class = "plain-help", style = "margin-top: 8px;",
              tags$b("Pareto frontier: "),
              "No other evaluated strategy has both equal or lower cost and equal or fewer infected herd-years, with at least one strict improvement.",
              tags$br(),
              tags$b("Suggested compromise: "),
              "The knee point is an indicative choice among frontier strategies, not a universally optimal policy."
            )
          )
        ),
        fluidRow(
          box(
            width = 12, title = "Expected herd detection sensitivity (HSe) — year 1", status = "primary", solidHeader = TRUE,
            tags$p(class = "plain-help", "Probability that a truly infected herd is detected by the whole programme in the first surveillance year. This is an expected probability, not the proportion actually detected."),
            plotOutput("optimization_hse_parameter_plot", height = 390),
            tags$p(class = "plain-help", "Vertical bars: P25–P75 across Monte Carlo repetitions (25th–75th percentiles)."),
            tags$details(
              tags$summary("Other HSe indicators (advanced)"),
              selectInput(
                "opt_hse_curve_metric", "HSe indicator",
                choices = c(
                  "Expected whole-programme HSe — year 1" = "year1",
                  "Expected whole-programme HSe — full horizon (descriptive)" = "whole",
                  "Expected diagnostic HSe — all infected herds" = "diagnostic_scenario",
                  "Expected conditional diagnostic HSe — infected herds actually tested" = "diagnostic_conditional"
                ), selected = "year1"
              ),
              plotOutput("optimization_hse_detailed_plot", height = 360)
            )
          )
        ),
        fluidRow(
          box(
            width = 12, title = "Detailed results and export", status = "info", solidHeader = TRUE,
            uiOutput("optimization_download_ui"),
            tags$details(
              tags$summary("Show full strategy results table"),
              tags$div(style = "padding-top: 12px;", DTOutput("optimization_table"))
            ),
            tags$p(class = "plain-help", "The Excel includes per-repetition strategy results, separated economic cost components, metadata and an explanatory note. The reference is reused rather than simulated independently. Scientific diagnostics remain accessible in Scientific audit.")
          )
        )
        ), # End successful-result conditionalPanel
        # A failed comparison must not leave empty charts and tables on screen.
        conditionalPanel(
          condition = "output.optimization_display_ready == 'failed'",
          fluidRow(
            box(width = 12, title = "Strategy comparison unavailable",
                status = "warning", solidHeader = TRUE,
                uiOutput("optimization_summary_ui"))
          )
        )
      ),

      # ==============================================================
      # 5. VALIDATION & EXPORTS
      # ==============================================================
      tabItem(
        tabName = "validation",
        tags$div(
          class = "step-banner",
          h3("Scientific audit"),
          p("Optional detailed checks and diagnostics for scientific review. Results and comparison exports are available in Steps 3 and 4.")
        ),

        fluidRow(
          box(
            width = 12, title = "Consistency checks", status = "primary", solidHeader = TRUE,
            tabsetPanel(
              tabPanel("Main checks", DTOutput("checks_table")),
              tabPanel("Movement years", DTOutput("movement_table")),
              tabPanel(
                "Slaughterhouse years", value = "slaughter_years_tab",
                conditionalPanel("input.consider_slaughter == true", DTOutput("slaughter_year_table"))
              ),
              tabPanel("Duplicates", DTOutput("duplicates_table")),
              tabPanel("Quantiles", DTOutput("quantile_table")),
              tabPanel("Annual detailed data", DTOutput("summary_table")),
              tabPanel("Cost diagnostics", DTOutput("cost_diagnostic_table")),
              tabPanel(
                "Economic audit",
                tags$div(
                  class = "plain-help",
                  tags$strong("Audit logic: "),
                  "each row is one surveillance year in one Monte Carlo repetition; repetitions are never summed. Cattle examined at the slaughterhouse have zero direct surveillance cost. A slaughterhouse screening false positive alone never triggers herd depopulation; only >=1 truly infected detected animal (animal TP, equivalent here to perfect laboratory confirmation) does. For herds with a true slaughterhouse detection, cattle already routinely slaughtered in that herd/year are excluded from the culling cost. Diagnostic-only depopulations do not receive this slaughterhouse exclusion. The cost reconciliation error should be 0. Sort by Total modelled cost to identify expensive repetitions."
                ),
                DTOutput("economic_audit_table")
              ),
              tabPanel(
                "Computation performance",
                tags$div(
                  class = "plain-help",
                  tags$strong("Execution configuration: "),
                  "the first table records the backend, requested/used workers, chunk count and data.table thread policy. The timing table is populated only when detailed profiling is enabled."
                ),
                DTOutput("execution_info_table"),
                tags$hr(),
                tags$div(
                  class = "plain-help",
                  tags$strong("How to read the profiling table: "),
                  "rows with timing_level = 'detail' break down internal stages. The 'diagnostic_and_slaughterhouse_surveillance' row is an inclusive total and must not be added to its details. timing_level = 'global' measures final result construction after all repetitions."
                ),
                DTOutput("timing_table")
              ),
              tabPanel(
                "Slaughterhouse surveillance", value = "slaughter_table_tab",
                conditionalPanel("input.consider_slaughter == true", DTOutput("slaughter_diagnostic_table"))
              )
            )
          )
        )

      ),

      # ==============================================================
      # 6. AIDE / GLOSSAIRE
      # ==============================================================
      tabItem(
        tabName = "help",
        tags$div(
          class = "step-banner",
          h3("Help & definitions"),
          p("Definitions, modelling conventions, interpretation limits and reproducibility guidance.")
        ),
        fluidRow(
          box(
            width = 12, title = "Essential information before interpreting or sharing results", status = "info", solidHeader = TRUE,
            tags$ul(
              tags$li(tags$strong("Reference date: "), "ages are calculated from the inventory snapshot date, which is pre-filled with today's date and must be verified against the uploaded data."),
              tags$li(tags$strong("Age rules: "), "the demographic threshold at 15 years is independent of the optional maximum age for diagnostic sampling; there is no compulsory testing of cattle solely because they exceed 15 years."),
              tags$li(tags$strong("Economic interpretation: "), "a zero unit cost yields zero for that cost component. All unit costs are scenario assumptions, not observed prices unless independently justified."),
              tags$li(tags$strong("Strategy comparison: "), "the Pareto frontier and geometric knee are descriptive results based on mean simulated costs and infected herd-years. A knee is not a validated policy optimum; uncertainty between strategies requires repetition-level analysis."),
              tags$li(tags$strong("Scientific scope: "), "passing consistency checks verifies selected computational identities; it does not establish biological validity, predictive accuracy or transferability to another population or disease."),
              tags$li(tags$strong("Data protection: "), "detailed exports and logs may include source herd identifiers. Anonymise or restrict access before sharing; security and data protection of any public deployment require a separate operational review.")
            )
          )
        ),
        conditionalPanel(
          "input.app_mode == 'advanced'",
        fluidRow(
          box(
            width = 6, title = "Interpretation guide", status = "info", solidHeader = TRUE,
            h4("Diagnostic programmes"),
            p("Conventional testing represents individual or pooled serological tests. Test accuracy and eligibility must be adapted to the disease and diagnostic protocol; these options do not recreate every real-world decision tree. Slaughterhouse surveillance is a separate optional pathway in Advanced mode."),
            p(tags$strong("Conventional individual testing: "), "eligible cattle are selected individually. Tests 1 and 2 can be combined in series or in parallel. In series, only Test-1-positive cattle receive Test 2; in parallel, both tests are performed on the same sample."),
            p(tags$strong("Conventional pooled testing: "), "selected cattle are allocated without replacement to pools up to the user-defined maximum size. Test 1 is performed on the pools. When a pool is positive, only cattle belonging to that positive pool receive individual Test 2."),
            p(tags$strong("Bulk-milk surveillance: "), "a distinct programme restricted to dairy herds. It can be used alone or combined with conventional testing in non-dairy herds. One bulk-milk sample is analysed per selected herd; after a positive result, individual Test 2 is performed according to the selected follow-up sampling rule."),
            p("Diagnostic performance is defined for the unit actually analysed. Pool and bulk-milk Se/Sp are therefore entered directly and are not automatically derived from individual-test performance."),
            p("Any animal positive at the final individual diagnostic stage is treated as a reactor, is considered slaughtered, and undergoes perfect reference-laboratory confirmation in the model. If at least one reactor is truly infected, the whole herd is removed; otherwise the herd remains in place. By explicit model assumption, reactor-only culling is counted economically but does not alter herd size or future age structure."),
            h4("Herd sensitivity (HSe)"),
            p(tags$strong("General definition: "), "HSe is the probability of detecting at least one truly infected animal, conditional on the herd being truly infected and being subjected to the surveillance programme considered."),
            p(tags$strong("Expected HSe: "), "the analytical probability of detection calculated from the simulated herd state and the parameter values used in that repetition. Once these values are fixed, the expected-HSe calculation adds no extra random draw."),
            p(tags$strong("Simulated HSe: "), "the proportion of infected herds actually detected in the Monte Carlo realisations. It depends on random draws and can vary between repetitions. With enough repetitions, its average should generally approach the expected HSe."),
            p(tags$strong("Individual testing: "), "expected HSe integrates hypergeometric sampling and the individual sensitivity of the strategy. In series, s = Se1 × Se2; in parallel, s = 1 − (1 − Se1)(1 − Se2), under conditional independence."),
            p(tags$strong("Pooled testing: "), "expected HSe integrates the hypergeometric number of infected sampled cattle, their random allocation among pools, pool-test sensitivity and the probability that at least one infected animal from a positive pool is positive on individual Test 2."),
            p(tags$strong("Bulk milk: "), "expected HSe combines herd-level bulk-milk sensitivity with the probability of detecting at least one infected animal during individual follow-up."),
            p(tags$strong("Scenario HSe: "), "the model also calculates sensitivity across all infected herds. An infected herd not covered by the rotation or excluded by the risk filter contributes 0 to this scenario-level probability."),
            p(tags$strong("Slaughterhouse HSe: "), "calculated from the number of cattle examined, the infected cattle actually present in the relevant age groups and global or age-specific slaughterhouse sensitivity. Specificity does not enter this true-detection probability."),
            p(tags$strong("Whole-programme HSe: "), "the probability of true detection by at least one pathway, diagnostic or slaughterhouse. The expected value combines both pathways as 1 − (1 − HSe_diagnostic) × (1 − HSe_slaughterhouse), under conditional independence between the two surveillance processes. The simulated version uses the union of realised detections and never double-counts a herd detected by both pathways."),
            p(tags$strong("Specificity and HSe: "), "specificity affects false positives and therefore follow-up workload, but it does not directly enter the probability of true detection of at least one infected animal."),
            h4("How to read boxplots"),
            p("For a given year, each Monte Carlo repetition produces one value. The line inside the box is the median. The lower and upper edges are P25 and P75, so the box contains the central 50% of repetitions. Whiskers extend to the most extreme values within 1.5 × IQR; observations beyond them are displayed as outliers but are not removed from the results."),
            h4("Why do results differ between repetitions?"),
            p("The model is stochastic: some events are random. Repetitions quantify this variability rather than hiding it.")
          ),
          box(
            width = 6, title = "Glossary", status = "info", solidHeader = TRUE,
            tags$dl(
              class = "glossary",
              tags$dt("Infected herd"), tags$dd("A herd containing at least one infected animal in the latent model state."),
              tags$dt("Prevalence"), tags$dd("Proportion of infected individuals or herds in a population."),
              tags$dt("Sensitivity (Se)"), tags$dd("Probability that a truly positive unit is detected as positive. The unit may be an animal, a pool or a bulk-milk sample depending on the programme."),
              tags$dt("Specificity (Sp)"), tags$dd("Probability that a truly negative unit is correctly identified as negative."),
              tags$dt("True positive (TP)"), tags$dd("A truly infected animal detected as positive."),
              tags$dt("False positive (FP)"), tags$dd("A non-infected animal detected as positive."),
              tags$dt("True-positive herd"), tags$dd("A truly infected herd with a positive result for the diagnostic strategy considered. This does not necessarily imply that an animal-level TP was observed."),
              tags$dt("Confirmed herd infection"), tags$dd("At least one truly infected animal is positive under the diagnostic strategy and therefore positive under the assumed-perfect confirmatory test."),
              tags$dt("Expected herd sensitivity (HSe)"), tags$dd("Conditional probability of detecting at least one truly infected animal in an infected herd that is actually tested."),
              tags$dt("Expected whole-programme HSe — year 1"), tags$dd("Expected probability that an infected herd present in the first surveillance year is truly detected by at least one active pathway (diagnostic and/or slaughterhouse). It is measured before the compared strategies can change the epidemiological state and is used as a simple measure of detection ability."),
              tags$dt("Infected herd-year"), tags$dd("One infected herd present at one annual surveillance state. For example, 10 infected herds present for 3 annual surveillance states contribute 30 infected herd-years. Lower mean infected herd-years indicate less infection burden over the simulated horizon."),
              tags$dt("Inventory reference date"), tags$dd("Calendar date of the livestock inventory snapshot; used to derive cattle age from birth dates. Incorrect dating changes the population age structure and can change diagnostic eligibility."),
              tags$dt("Demographic vs diagnostic age limits"), tags$dd("Demographic renewal uses age-dependent replacement, with an oldest-age threshold at 15 years. Diagnostic sampling uses its own minimum age and optional maximum; these rules must not be conflated."),
              tags$dt("Pareto dominance"), tags$dd("A strategy is dominated on the plotted means if another strategy has no greater cumulative cost and no greater infected herd-year burden, with a strict improvement in at least one objective. This is not a statistical test."),
              tags$dt("Simulated herd detection (realised HSe)"), tags$dd("The proportion of infected herds actually detected in a simulated year, for the surveillance population and pathway specified. This realised result is distinct from expected HSe."),
              tags$dt("Knee point"), tags$dd("An indicative compromise on the non-dominated cost–infected-herd-years frontier, where further reductions in infection burden require progressively greater additional cost. It is not a unique statistical optimum."),
              tags$dt("Median"), tags$dd("Central value across repetitions: 50% of simulations are lower and 50% are higher."),
              tags$dt("P25–P75 / interquartile range"), tags$dd("Interval containing the central half of repetition results.")
            )
          )
        )
        ),
        conditionalPanel(
          "input.app_mode == 'guided'",
          fluidRow(
            box(
              width = 6, title = "How Simplified mode works", status = "info", solidHeader = TRUE,
              h4("Diagnostic programmes"),
              p(tags$strong("Individual serology: "), "eligible cattle are sampled individually. Tests 1 and 2 can be combined in series or in parallel."),
              p(tags$strong("Pooled serology: "), "selected cattle are allocated without replacement to pools. Test 1 is performed on each pool; cattle from positive pools then receive individual Test 2."),
              p(tags$strong("Bulk-milk surveillance: "), "dairy herds can be monitored using one bulk-milk test per selected herd, followed by individual Test 2 after a positive bulk-milk result."),
              p("Pool and bulk-milk sensitivity and specificity are entered directly because they are characteristics of the unit actually tested."),
              h4("Fixed values and Monte Carlo repetitions"),
              p("Epidemiological and diagnostic values entered in Simplified mode remain fixed across surveillance years and Monte Carlo repetitions. The simulation itself remains stochastic: infection states, progression, movement-mediated transmission when enabled, cattle sampling and diagnostic outcomes are generated probabilistically."),
              p("The initial values are illustrative model defaults, not disease-specific estimates. Review and document them before scientific analyses."),
              h4("Confirmation and herd removal"),
              p("A final individual positive result is treated as a reactor and undergoes perfect confirmation in the model. If at least one reactor is truly infected, the herd is considered confirmed infected and is removed from subsequent simulated surveillance years. False-positive reactors contribute to culling cost, but by model assumption reactor-only culling does not alter future herd size or age structure."),
              h4("Optional movements"),
              p("When between-herd movements are disabled, herds cannot infect one another through animal movements; infection otherwise evolves within each herd under the shared surveillance programme. When enabled, historical movement records provide opportunities for infected cattle to introduce infection into destination herds.")
            ),
            box(
              width = 6, title = "Key definitions", status = "info", solidHeader = TRUE,
              tags$dl(
                class = "glossary",
                tags$dt("Infected herd"), tags$dd("A herd containing at least one infected animal in the latent simulated state."),
                tags$dt("Prevalence"), tags$dd("Proportion of infected herds or infected cattle in the relevant population."),
                tags$dt("Sensitivity (Se)"), tags$dd("Probability that a truly positive tested unit is detected as positive."),
                tags$dt("Specificity (Sp)"), tags$dd("Probability that a truly negative tested unit is correctly identified as negative."),
                tags$dt("True positive (TP)"), tags$dd("A truly infected animal detected as positive."),
                tags$dt("False positive (FP)"), tags$dd("A non-infected animal detected as positive."),
                tags$dt("Expected diagnostic HSe"), tags$dd("Modelled probability that the diagnostic surveillance programme truly detects an infected herd, accounting for whether that herd is scheduled and tested."),
                tags$dt("Simulated HSe"), tags$dd("Observed true-detection proportion across the simulated infected herds in a Monte Carlo realisation."),
                tags$dt("Monte Carlo repetition"), tags$dd("One complete stochastic realisation of the multi-year scenario using the fixed scientific values and random seed stream."),
                tags$dt("Median"), tags$dd("Central value across repetitions: 50% of simulated values are lower and 50% are higher."),
                tags$dt("P25–P75"), tags$dd("Interquartile interval containing the central 50% of repetition results.")
              )
            )
          ),
          fluidRow(
            box(
              width = 12, title = "Simplified interpretation notes", status = "warning", solidHeader = TRUE,
              tags$ul(
                tags$li("The individual cattle inventory is required. Between-herd movements are optional and affect the model only when explicitly enabled."),
                tags$li("For bulk-milk surveillance, dairy herds must be identified from an inventory category or a separate herd list."),
                tags$li("Expected HSe is an analytical true-detection probability; simulated HSe is retained as a Monte Carlo consistency indicator."),
                tags$li("Variation between repetitions reflects stochastic simulation variability because the scientific parameter values are fixed in Simplified mode."),
                tags$li("All entered costs must use the same currency. Leaving all costs at zero is valid for an epidemiological-only analysis, but cost outputs then have no comparative interpretation."),
                tags$li("Check the inventory reference date against your uploaded livestock snapshot. The date controls age-dependent sampling and is pre-filled with the current date."),
                tags$li("Consistency checks demonstrate selected accounting and logical identities, not external validation or fitness for regulatory decisions."),
                tags$li("For boxplots, the line is the median, the box spans P25–P75, and points beyond the whiskers are retained as simulated observations rather than discarded.")
              )
            )
          )
        ),
        conditionalPanel(
          "input.app_mode == 'advanced'",
        fluidRow(
          box(
            width = 12, title = "Main model assumptions — detailed reference", status = "warning", solidHeader = TRUE, collapsible = TRUE, collapsed = TRUE,
            h4("Time, infection and demography"),
            tags$ul(
              tags$li("The model time step is annual. Surveillance outputs are produced by year; epidemiological-state curves use 0 for the initial state, then 1 after one elapsed year, and so on."),
              tags$li("In every simulated year except the last, the sequence is: diagnostic and slaughterhouse surveillance, removal of confirmed infected herds, within-herd infection progression, annual ageing of all cattle and infection-neutral age-dependent replacement of cattle, then movements. Infection introduced by movements after surveillance can therefore first be detected at the following surveillance round."),
              tags$li("At initialization, herd prevalence is drawn by repetition and herd infection status is simulated. Within an infected herd, within-herd prevalence is required to be strictly greater than 0; the infected count then follows a zero-truncated binomial distribution, ensuring at least one infected animal."),
              tags$li("Within-herd progression is stochastic: new infections are drawn among susceptible cattle at each annual transition and infected counts are bounded by herd size."),
              tags$li("Age is calculated from birth date, remains fixed during a simulated year and increases at the annual transition."),
              tags$li("At initialization, cattle older than 15 years retain their actual age. At annual transitions, demographic replacement uses calibrated age-dependent probabilities, including replacement of animals above the 15-year demographic threshold. An entrant receives an age sampled from the observed under-one-year cattle in the inventory (with a zero-day fallback when no usable calves exist) and inherits the replaced animal's infection flag. This demographic operation preserves the infected-animal count within the herd; it is a model convention, not a biological assertion of neonatal infection."),
              tags$li("The demographic 15-year threshold is not a mandatory-testing rule. Cattle older than 15 years remain eligible for ordinary random diagnostic selection when no diagnostic maximum age is configured; when an age maximum is enabled, that separate diagnostic setting is applied. The model does not impose compulsory testing based solely on being older than 15 years."),
              tags$li("Herd size remains constant under this demographic recycling mechanism.")
            ),
            h4("Diagnostic tests and confirmation"),
            tags$div(class = "status-panel status-warn",
              tags$strong("Idealised confirmation assumption: "),
              "a final true-positive reactor is confirmed with perfect accuracy in the model. Laboratory confirmation sensitivity and specificity are not separately simulated. This assumption must be reported when interpreting detection and culling outcomes."
            ),
            tags$ul(
              tags$li("Individual conventional testing supports series and parallel strategies. Pooled testing is sequential: pool analysis followed by individual Test 2 only in cattle belonging to positive pools."),
              tags$li("In pooled testing, selected cattle are randomly allocated without replacement to pools up to the selected maximum size; the last pool may be smaller."),
              tags$li("Bulk-milk surveillance uses an independent rotation among dairy herds. In combined mode, dairy herds are never subjected to conventional serology; conventional testing is restricted to non-dairy herds."),
              tags$li("Dairy/non-dairy status comes from input data and remains constant over the simulated horizon, including after repopulation."),
              tags$li("For each Monte Carlo repetition and surveillance year, one Se and one Sp value are drawn for each relevant diagnostic stage and shared by all corresponding tested units in that repetition-year. A non-deterministic Se/Sp distribution represents genuine between-surveillance-campaign (year-to-year) variation in effective diagnostic performance; it does not represent animal-to-animal variation and is not interpreted as epistemic uncertainty about one fixed test-performance value. Se and Sp use independent reproducible random sub-streams. Pool and bulk-milk Se/Sp are unit-specific parameters and are not derived from individual Se/Sp."),
              tags$li("Conditional on the relevant latent state, primary-stage and individual Test-2 outcomes are assumed independent. The same assumption applies between pool or bulk-milk results and individual follow-up results."),
              tags$li("Expected HSe is an analytical true-detection probability, while simulated HSe is retained separately as a Monte Carlo consistency indicator. In Step 4, expected whole-programme HSe in year 1 is reported as detection ability before strategies alter the epidemiological state. Full-horizon HSe is descriptive because later infected herds depend on the strategy itself."),
              tags$li("When the final individual diagnostic result contains only false-positive reactors, those reactors are considered slaughtered and contribute to culling cost, but the herd is not depopulated. By explicit model assumption, this reactor-only culling does not alter herd size or subsequent age structure."),
              tags$li("If repopulation is enabled, a depopulated herd may re-enter after the selected delay with the same herd_id and rotation group, fully uninfected and using its reference demographic profile for the return year.")
            ),
            h4("Parameter distributions"),
            p("Epidemiological distributions describe the selected range of scenario assumptions. Diagnostic sensitivity and specificity (Se/Sp) are drawn once per Monte Carlo repetition and simulated year, then shared by all animals or samples tested at that stage during that campaign."),
            h4("Risk-based active surveillance"),
            tags$ul(
              tags$li("When the risk filter is enabled, active surveillance is restricted to herds meeting the selected risk criteria. This restriction applies to individual serology, pooled serology and bulk-milk surveillance; it does not restrict passive/slaughterhouse surveillance."),
              tags$li("At baseline (state 0, immediately before the first surveillance round), herd-size criteria use the uploaded population file and movement-based criteria use the sampled historical movement year. Historical baseline movements are risk covariates only: they do not alter infection status or move infected cattle before the first surveillance round."),
              tags$li("From year 2 onward, movement-based risk criteria are calculated from the simulated movement interval immediately preceding that surveillance round.")
            ),
            h4("Movements and slaughterhouse surveillance"),
            tags$ul(
              tags$li("Historical calendar years are sampled with replacement separately for each simulated surveillance year and Monte Carlo repetition. At baseline (state 0, immediately before the first surveillance round), the sampled movement year is used to calculate movement-based risk eligibility from the uploaded movement and population files; it is not used to propagate infection before surveillance. When slaughterhouse surveillance is enabled, sampling is restricted to years present in both movement and slaughterhouse inputs and the same sampled calendar year is used by both sources. From surveillance year 2 onward, that movement year also supplies the simulated movement interval immediately preceding surveillance. If slaughterhouse surveillance is disabled, movement years are sampled from all usable movement years."),
              tags$li("Only movements between herds present in the simulated population are used. Herd size remains constant; only infected cattle selected into movement flows are explicitly represented."),
              tags$li("When several annual routes leave the same source without usable chronology, infected exports are allocated probabilistically across routes according to their annual volumes. All exports are determined before imports are applied, so a herd newly infected during the movement phase does not re-export infection in that same annual phase."),
              tags$li("Sampling historical years with replacement is intentional: it propagates the observed interannual variability in movement and slaughterhouse activity without assuming that the chronological order or trend of the historical series will continue during the simulated future. Using a single shared calendar year for both sources preserves their same-year dependence. Deterministic repetition-specific random sub-streams preserve exact reproducibility."),
              tags$li("Diagnostic and slaughterhouse surveillance are evaluated on the same herd state within a year. A herd may be detected by both pathways, but depopulation is counted only once."),
              tags$li("Slaughterhouse Se/Sp are drawn at the annual surveillance-campaign level for each Monte Carlo repetition and surveillance year (and by age class when age-specific performance is selected). The resulting value is shared by all corresponding slaughterhouse-tested units in that repetition-year. These distributions therefore represent between-campaign performance variation rather than animal-level variation or uncertainty about one fixed Se/Sp value. Independent random sub-streams are used for Se, Sp, surveillance-sample composition and test outcomes; a global Se or Sp keeps the same sub-stream even if only the other performance measure switches between global and age-specific mode."),
              tags$li("The slaughterhouse file contains herd_id and Year. In global mode it also contains n_examined. When Se or Sp is age-dependent, the four age-specific examined counts are used; duplicate herd_id × Year records are consolidated by addition."),
              tags$li("Explicit slaughterhouse assumption: historical examined counts are treated only as a surveillance sample from the current simulated herd state; examined cattle are not demographic removals. The number used by the surveillance model is capped by current herd size, and in age-specific mode each age-group count is additionally capped by the current population of that age group. Raw requested counts and the amount removed by these caps are reported in validation/results diagnostics.")
            ),
            h4("Inputs, exclusions, costs and decision analysis"),
            tags$ul(
              tags$li("All cattle counts are discrete: animal counts in input files must be integers and decimal counts are never silently rounded."),
              tags$li("Inventory: one row per animal; herd_id and birth_date are required; animal_id is optional and supports duplicate checking."),
              tags$li("Movements: source_herd_id, destination_herd_id, year and n_animals are mapped in the interface."),
              tags$li("All costs in a scenario must use the same currency. The ISO currency code is stored with outputs; no exchange-rate conversion is performed."),
              tags$li("Step 4 compares strategies using mean cumulative cost and mean infected herd-years per repetition over the full simulated horizon; both are minimized. One infected herd present at one annual surveillance state contributes one infected herd-year. Expected whole-programme HSe in year 1 is reported separately as detection ability before strategies alter the epidemiological state. Full-horizon HSe is descriptive. The geometric knee is an indicative cost–impact compromise, not a statistically validated or unique optimum."),
              tags$li("Compare strategies varies only the parameter families selected in its grid (rotation groups, conventional sample size, pool size, annual dairy-herd participation and bulk-milk follow-up sample size). Different test algorithms, slaughterhouse inclusion and other scientific options require distinct base scenarios. Up to 24 candidate combinations are allowed per grid."),
              tags$li("The Replicate_Results sheet records one row per strategy and repetition for analysis of uncertainty. Matching repetition IDs facilitate comparisons but do not alone guarantee perfect coupling of every random draw when strategies execute different code paths. A 'Current' reference may have a different number of repetitions and may reuse trajectories from Step 3; treat it as context rather than an independently simulated candidate."),
              tags$li("The tool models only the cost components explicitly entered (testing, sample collection, travel and modelled slaughter); it does not automatically include indirect production losses, the monetary value of infection reduction, discounting or a complete societal cost-benefit analysis. Report the cost perspective and excluded components."),
              tags$li("Input and detailed export files may contain sensitive herd identifiers. Use approved institutional storage, limit access and de-identify outputs before public sharing. Deployment as a public web service requires a separate privacy, security and operational assessment.")
            )
          )
        )
        )
      )
    )
  )
)

# -----------------------------
# 3) Serveur
# -----------------------------
server <- function(input, output, session) {
  sim_results <- reactiveVal(NULL)
  optimization_results <- reactiveVal(NULL)
  optimization_repetitions <- reactiveVal(NULL)
  optimization_status <- reactiveVal("Run a scenario in Step 2 first, then evaluate the strategies to compare.")

  # The Step 4 results area is shown only after a successful evaluation.
  # Keeping this output active while its panel is hidden is necessary for
  # the client-side conditionalPanel to detect the transition to 'ready'.
  output$optimization_display_ready <- renderText({
    dat <- optimization_results()
    if (is.null(dat)) return("not_ready")
    # Show charts only when at least one candidate has usable results.
    # A reference-only row or a table of failed candidates is insufficient.
    valid <- !is.na(dat$status) & dat$status == "OK" &
      !is.na(dat$is_baseline) & !dat$is_baseline &
      is.finite(dat$cumulative_cost_mean) & is.finite(dat$infected_herd_years_mean)
    if (any(valid)) "ready" else "failed"
  })
  outputOptions(output, "optimization_display_ready", suspendWhenHidden = FALSE)

  # A deliberately explicit transition: entering the simplified interface
  # overwrites some advanced Shiny values. Warn rather than silently resetting
  # a previously configured advanced scenario; it is not auto-restored.
  advanced_mode_visited <- reactiveVal(FALSE)
  observeEvent(input$app_mode, {
    if (identical(as.character(input$app_mode %||% ""), "advanced")) advanced_mode_visited(TRUE)
  }, ignoreInit = FALSE)

  output$mode_controls_ui <- renderUI({
    mode <- as.character(input$app_mode %||% "")
    if (!(mode %in% c("guided", "advanced"))) return(NULL)
    label <- if (identical(mode, "guided")) "Simplified mode" else "Advanced mode"
    tags$div(
      class = "mode-sidebar-controls",
      tags$div(class = "mode-sidebar-title", label),
      tags$div(
        class = "mode-sidebar-help",
        if (identical(mode, "guided"))
          "Fixed scientific parameter values and a focused diagnostic-surveillance workflow."
        else
          "Complete scientific parameterisation and validation tools."
      ),
      actionButton("change_mode", "Change mode", icon = icon("arrow-left"), class = "btn-default btn-sm")
    )
  })

  output$sidebar_menu <- renderMenu({
    mode <- as.character(input$app_mode %||% "")
    if (identical(mode, "guided")) {
      return(sidebarMenu(
        id = "tabs",
        menuItem("1. Data", tabName = "data", icon = icon("file-import")),
        menuItem("2. Scenario", tabName = "params", icon = icon("sliders")),
        menuItem("3. Results", tabName = "results", icon = icon("chart-line")),
        menuItem("Help & definitions", tabName = "help", icon = icon("circle-question"))
      ))
    }
    if (identical(mode, "advanced")) {
      return(sidebarMenu(
        id = "tabs",
        menuItem("Introduction", tabName = "introduction", icon = icon("circle-info")),
        menuItem("1. Data", tabName = "data", icon = icon("file-import")),
        menuItem("2. Scenario", tabName = "params", icon = icon("sliders")),
        menuItem("3. Results", tabName = "results", icon = icon("chart-line")),
        menuItem("Compare strategies", tabName = "optimization", icon = icon("balance-scale")),
        menuItem("Scientific audit", tabName = "validation", icon = icon("clipboard-check")),
        menuItem("Help & definitions", tabName = "help", icon = icon("circle-question"))
      ))
    }
    sidebarMenu(
      id = "tabs",
      menuItem("Choose mode", tabName = "start", icon = icon("compass"), selected = TRUE)
    )
  })

  observeEvent(input$choose_guided, {
    if (isTRUE(advanced_mode_visited())) {
      showModal(modalDialog(
        title = "Switch to Simplified mode?",
        p("Simplified mode disables advanced modules and replaces some parameter distributions and values with fixed values. Previously configured Advanced mode settings will not automatically be restored."),
        p("Save your scenario details before continuing. You will need to review the scientific inputs if you later return to Advanced mode."),
        footer = tagList(
          modalButton("Cancel"),
          actionButton("confirm_enter_simplified", "Continue to Simplified mode", class = "btn-warning")
        ),
        easyClose = TRUE
      ))
    } else {
      updateTextInput(session, "app_mode", value = "guided")
    }
  }, ignoreInit = TRUE)

  observeEvent(input$confirm_enter_simplified, {
    removeModal()
    updateTextInput(session, "app_mode", value = "guided")
  }, ignoreInit = TRUE)

  observeEvent(input$choose_advanced, {
    updateTextInput(session, "app_mode", value = "advanced")
  }, ignoreInit = TRUE)

  observeEvent(input$change_mode, {
    updateTextInput(session, "app_mode", value = "")
  }, ignoreInit = TRUE)

  observeEvent(input$app_mode, {
    mode <- as.character(input$app_mode %||% "")
    target <- if (mode %in% c("guided", "advanced")) "data" else "start"
    # The dynamic sidebar is rebuilt when the mode changes. Defer only the tab
    # update until the current output flush; the callback intentionally uses the
    # already-computed target and never reads reactive input$ values.
    session$onFlushed(function() {
      updateTabItems(session, "tabs", target)
    }, once = TRUE)
  }, ignoreInit = FALSE)

  # Keep displayed optimization results synchronized with the exact design that
  # generated them. Budget/target fields and plot-view selectors are deliberately
  # excluded because they are post-processing choices and do not require a rerun.
  optimization_design_signature <- reactive({
    list(
      opt_n_rep = input$opt_n_rep,
      opt_vary_group_divisor = input$opt_vary_group_divisor,
      opt_group_divisors = input$opt_group_divisors,
      opt_vary_sample_size = input$opt_vary_sample_size,
      opt_sample_sizes = input$opt_sample_sizes,
      opt_vary_pool_size = input$opt_vary_pool_size,
      opt_pool_sizes = input$opt_pool_sizes,
      opt_vary_bulk_percent = input$opt_vary_bulk_percent,
      opt_bulk_percents = input$opt_bulk_percents,
      opt_vary_bulk_followup_size = input$opt_vary_bulk_followup_size,
      opt_bulk_followup_sizes = input$opt_bulk_followup_sizes,
      opt_include_baseline = input$opt_include_baseline
    )
  })
  last_optimization_design_signature <- reactiveVal(NULL)
  observeEvent(optimization_design_signature(), {
    current <- optimization_design_signature()
    previous <- last_optimization_design_signature()
    if (!is.null(previous) && !identical(current, previous) && !is.null(optimization_results())) {
      optimization_results(NULL)
      optimization_repetitions(NULL)
      optimization_status("Optimization settings changed; evaluate the strategies again.")
    }
    last_optimization_design_signature(current)
  }, ignoreInit = FALSE)
  last_input_bundle <- reactiveVal(NULL)
  run_status_text <- reactiveVal("Waiting for Run simulation.")
  log_step <- function(txt) {
    cat(format(Sys.time(), "%H:%M:%S"), "-", txt, "\n")
    flush.console()
  }


  surveillance_program_input <- function() {
    program <- as.character(input$surveillance_program %||% "serology_only")
    if (!(program %in% c("serology_only", "bulk_only", "combined"))) "serology_only" else program
  }

  bulk_milk_enabled_input <- function() {
    surveillance_program_input() %in% c("bulk_only", "combined")
  }

  bulk_milk_program_mode_input <- function() {
    if (identical(surveillance_program_input(), "bulk_only")) "bulk_only" else "combined"
  }

  classic_testing_enabled_input <- function() {
    !identical(surveillance_program_input(), "bulk_only")
  }
  
  diagnostic_pathway_current <- reactive({
    res <- sim_results()
    if (!is.null(res) && !is.null(res$params$diagnostic_pathway)) return(res$params$diagnostic_pathway)
    input$diagnostic_pathway %||% "individual"
  })

  bulk_milk_enabled_current <- reactive({
    res <- sim_results()
    if (!is.null(res) && !is.null(res$params$enable_bulk_milk)) return(isTRUE(res$params$enable_bulk_milk))
    bulk_milk_enabled_input()
  })

  bulk_milk_program_mode_current <- reactive({
    res <- sim_results()
    if (!is.null(res) && !is.null(res$params$bulk_milk_program_mode)) {
      return(as.character(res$params$bulk_milk_program_mode))
    }
    as.character(bulk_milk_program_mode_input())
  })

  classic_testing_enabled_current <- reactive({
    !(bulk_milk_enabled_current() && identical(bulk_milk_program_mode_current(), "bulk_only"))
  })

  diagnostic_strategy_current <- reactive({
    res <- sim_results()
    if (!is.null(res) && !is.null(res$params$test_strategy)) return(res$params$test_strategy)
    if (!identical(diagnostic_pathway_current(), "individual")) return("series")
    input$test_strategy %||% "series"
  })

  output$diagnostic_strategy_scheme_ui <- renderUI({
    pathway <- diagnostic_pathway_current()
    strategy <- diagnostic_strategy_current()
    confirmation_line_test2 <- tags$div(
      style = "margin-top:10px; font-weight:600;",
      "Positive individual Test 2 → reactor animal slaughtered for reference-laboratory confirmation → herd infection confirmed if ≥ 1 reactor is truly infected"
    )
    confirmation_line_parallel <- tags$div(
      style = "margin-top:10px; font-weight:600;",
      "Positive final individual result (Test 1 OR Test 2) → reactor animal slaughtered for reference-laboratory confirmation → herd infection confirmed if ≥ 1 reactor is truly infected"
    )

    serology_scheme <- if (!classic_testing_enabled_current()) {
      NULL
    } else if (identical(pathway, "sample_pool")) {
      tags$div(
        class = "status-panel status-ok",
        tags$strong("Conventional testing — sample pools"),
        tags$pre(
          style = "margin-top:10px; background:#fff; border:1px solid #e2e7eb; padding:12px; font-size:14px; line-height:1.35;",
          paste(c(
            "SELECTED CATTLE",
            "        ↓",
            "CREATE POOLS",
            "        ↓",
            "TEST EACH POOL",
            "   ↙             ↘",
            "negative         positive",
            "                  ↓",
            "ONLY CATTLE FROM THIS POOL ARE TESTED",
            "          WITH INDIVIDUAL TEST 2"
          ), collapse = "\n")
        ),
        tags$div(class = "plain-help", "The last pool may be smaller than the maximum pool size."),
        confirmation_line_test2
      )
    } else if (identical(strategy, "parallel")) {
      tags$div(
        class = "status-panel status-ok",
        tags$strong("Conventional testing — individual tests in parallel"),
        tags$pre(
          style = "margin-top:10px; background:#fff; border:1px solid #e2e7eb; padding:12px; font-size:14px; line-height:1.35;",
          paste(c(
            "              SAME SAMPLE",
            "              ↙             ↘",
            "          TEST 1           TEST 2",
            "              ↘             ↙",
            "        positive result if Test 1 OR Test 2"
          ), collapse = "\n")
        ),
        confirmation_line_parallel
      )
    } else {
      tags$div(
        class = "status-panel status-ok",
        tags$strong("Conventional testing — individual tests in series"),
        tags$pre(
          style = "margin-top:10px; background:#fff; border:1px solid #e2e7eb; padding:12px; font-size:14px; line-height:1.35;",
          paste(c(
            "INDIVIDUAL TEST 1",
            "   ↙        ↘",
            "negative    positive",
            "              ↓",
            "       INDIVIDUAL TEST 2"
          ), collapse = "\n")
        ),
        confirmation_line_test2
      )
    }

    tank_scheme <- if (bulk_milk_enabled_current()) {
      tags$div(
        class = "status-panel status-ok", style = "margin-top:10px;",
        tags$strong(if (identical(bulk_milk_program_mode_current(), "bulk_only")) "Programme — bulk milk only" else "Programme — bulk milk + conventional testing"),
        tags$pre(
          style = "margin-top:10px; background:#fff; border:1px solid #e2e7eb; padding:12px; font-size:14px; line-height:1.35;",
          paste(c(
            "DAIRY-HERD-SPECIFIC ROTATION",
            "        ↓",
            "BULK MILK",
            "   ↙             ↘",
            "negative         positive",
            "                  ↓",
            "          INDIVIDUAL FOLLOW-UP",
            "                  ↓",
            "          INDIVIDUAL TEST 2"
          ), collapse = "\n")
        ),
        tags$div(
          class = "plain-help",
          if (identical(bulk_milk_program_mode_current(), "bulk_only")) {
            "No conventional serum testing is performed in this mode."
          } else {
            "Dairy herds are assigned exclusively to the bulk-milk programme; conventional testing is restricted to non-dairy herds."
          }
        ),
        confirmation_line_test2
      )
    } else NULL

    tagList(serology_scheme, tank_scheme)
  })

  hse_help_for_pathway <- function(pathway, bulk_enabled = FALSE, classic_enabled = TRUE) {
    serum_txt <- if (identical(pathway, "sample_pool")) {
      "For conventional pooled testing, HSe analytically integrates cattle selection, allocation to pools, pool-test sensitivity and individual Test-2 sensitivity."
    } else {
      "For conventional individual testing, HSe integrates cattle sampling and the sensitivities of the individual testing strategy."
    }
    if (isTRUE(bulk_enabled) && !isTRUE(classic_enabled)) {
      return("HSe = probability of detecting at least one truly infected animal among infected herds actually tested by bulk milk. It combines herd-level bulk-milk sensitivity with the probability of detection during individual Test-2 follow-up.")
    }
    if (isTRUE(bulk_enabled)) {
      paste0(
        "HSe = probability of detecting at least one truly infected animal among infected herds actually subjected to one of the surveillance programmes. ",
        serum_txt,
        " For a herd tested by bulk milk, it combines herd-level bulk-milk sensitivity with the probability of detection during individual follow-up."
      )
    } else {
      paste0("HSe = probability of detecting at least one truly infected animal in an infected herd that is actually tested. ", serum_txt)
    }
  }

  output$diagnostic_plot_tabs_ui <- renderUI({
    pathway <- diagnostic_pathway_current()
    strategy <- diagnostic_strategy_current()
    bulk_enabled <- bulk_milk_enabled_current()
    classic_enabled <- classic_testing_enabled_current()

    if (!classic_enabled) {
      base_tabs <- list(
        tabPanel("Individual Test 2 — herds", plotOutput("plot_troupeaux_test2", height = 430)),
        tabPanel("Individual Test 2 — cattle", plotOutput("plot_animaux_test2", height = 430))
      )
      strategy_tabs <- list()
    } else if (identical(pathway, "individual")) {
      base_tabs <- list(
        tabPanel("Test 1 — herds", plotOutput("plot_troupeaux_test1", height = 430)),
        tabPanel("Test 1 — cattle", plotOutput("plot_animaux_test1", height = 430)),
        tabPanel("Test 2 — herds", plotOutput("plot_troupeaux_test2", height = 430)),
        tabPanel("Test 2 — cattle", plotOutput("plot_animaux_test2", height = 430))
      )
      strategy_tabs <- if (identical(strategy, "parallel")) {
        list(
          tabPanel("Combined Test 1 + Test 2 result — herds", plotOutput("plot_troupeaux_diagnostic_final", height = 430)),
          tabPanel("Combined Test 1 + Test 2 result — cattle", plotOutput("plot_animaux_diagnostic_final", height = 430))
        )
      } else list()
    } else {
      base_tabs <- list(
        tabPanel("Primary step — pools", plotOutput("plot_primary_diagnostic", height = 520)),
        tabPanel("Individual Test 2 — herds", plotOutput("plot_troupeaux_test2", height = 430)),
        tabPanel("Individual Test 2 — cattle", plotOutput("plot_animaux_test2", height = 430))
      )
      strategy_tabs <- list()
    }

    tank_tabs <- if (bulk_enabled) {
      list(tabPanel("Bulk-milk surveillance", plotOutput("plot_bulk_milk_diagnostic", height = 520)))
    } else list()

    sensitivity_tabs <- list(
      tabPanel(
        "Expected herd sensitivity (HSe)",
        tags$div(class = "plain-help",
          "Expected probability of detecting an infected herd through each surveillance pathway."),
        plotOutput("plot_herd_sensitivity_expected", height = 650)
      ),
      tabPanel(
        "Simulated herd detection (realised HSe)",
        tags$div(class = "plain-help",
          "Percentage of infected herds actually detected in each simulated year."),
        plotOutput("plot_herd_sensitivity", height = 650)
      )
    )
    do.call(tabsetPanel, c(base_tabs, strategy_tabs, tank_tabs, sensitivity_tabs))
  })

  output$diagnostic_table_tabs_ui <- renderUI({
    pathway <- diagnostic_pathway_current()
    strategy <- diagnostic_strategy_current()
    bulk_enabled <- bulk_milk_enabled_current()
    classic_enabled <- classic_testing_enabled_current()

    summary_tabs <- list(tabPanel("Programme summary", DTOutput("primary_diagnostic_table")))
    if (!classic_enabled) {
      base_tabs <- list(
        tabPanel("Individual Test 2 — herds", DTOutput("troupeaux_test2_table")),
        tabPanel("Individual Test 2 — cattle", DTOutput("animaux_test2_table"))
      )
      strategy_tabs <- list()
    } else if (identical(pathway, "individual")) {
      base_tabs <- list(
        tabPanel("Test 1 — herds", DTOutput("troupeaux_test1_table")),
        tabPanel("Test 1 — cattle", DTOutput("animaux_test1_table")),
        tabPanel("Test 2 — herds", DTOutput("troupeaux_test2_table")),
        tabPanel("Test 2 — cattle", DTOutput("animaux_test2_table"))
      )
      strategy_tabs <- if (identical(strategy, "parallel")) {
        list(
          tabPanel("Combined Test 1 + Test 2 result — herds", DTOutput("troupeaux_diagnostic_final_table")),
          tabPanel("Combined Test 1 + Test 2 result — cattle", DTOutput("animaux_diagnostic_final_table"))
        )
      } else list()
    } else {
      base_tabs <- list(
        tabPanel("Individual Test 2 — herds", DTOutput("troupeaux_test2_table")),
        tabPanel("Individual Test 2 — cattle", DTOutput("animaux_test2_table"))
      )
      strategy_tabs <- list()
    }
    sensitivity_tabs <- list(
      tabPanel(
        "Herd sensitivity (HSe)",
        tags$div(class = "plain-help",
          "This table includes modelled detection probabilities and simulated detection percentages. An expected value is not the same as a detection actually observed in a repetition."),
        DTOutput("herd_sensitivity_table")
      )
    )
    do.call(tabsetPanel, c(summary_tabs, base_tabs, strategy_tabs, sensitivity_tabs))
  })

  # -------------------------------------------------------------------
  # Simplified mode: fixed-parameter adapter.
  # The original engine and validation logic continue to read the original
  # scientific input IDs. Simplified controls are therefore synchronised into those
  # IDs and all distribution selectors are forced to deterministic ("fixe").
  # A readiness check below prevents Run until the hidden scientific controls
  # exactly match the Simplified values, avoiding renderUI timing races.
  # -------------------------------------------------------------------
  parse_guided_number <- function(x) {
    if (is.null(x) || length(x) != 1L) return(NA_real_)
    if (is.numeric(x)) return(suppressWarnings(as.numeric(x)))
    txt <- trimws(as.character(x))
    if (!nzchar(txt)) return(NA_real_)
    suppressWarnings(as.numeric(gsub(",", ".", txt, fixed = TRUE)))
  }

  guided_percent_value <- function(x) {
    val <- parse_guided_number(x)
    if (!is.finite(val)) NA_real_ else val / 100
  }

  guided_validation_error <- reactive({
    if (!identical(as.character(input$app_mode %||% ""), "guided")) return(NULL)

    check_pct <- function(x, label, strictly_positive = FALSE) {
      val <- parse_guided_number(x)
      if (!is.finite(val)) return(paste0(label, " must be numeric."))
      if (val < 0 || val > 100) return(paste0(label, " must be between 0 and 100%."))
      if (strictly_positive && val <= 0) return(paste0(label, " must be strictly greater than 0%."))
      NULL
    }
    check_nonnegative <- function(x, label) {
      val <- parse_guided_number(x)
      if (!is.finite(val) || val < 0) paste0(label, " must be numeric and >= 0.") else NULL
    }

    err <- check_pct(input$g_herd_prev_pct, "Baseline infected-herd prevalence")
    err <- err %||% check_pct(input$g_within_prev_pct, "Within-herd prevalence", strictly_positive = TRUE)
    err <- err %||% check_pct(input$g_wh_growth_pct, "Annual within-herd progression")

    classic <- classic_testing_enabled_input()
    if (is.null(err) && classic && identical(input$diagnostic_pathway %||% "individual", "individual")) {
      err <- check_pct(input$g_test1_sens_pct, "Test 1 sensitivity")
      err <- err %||% check_pct(input$g_test1_spec_pct, "Test 1 specificity")
    }
    if (is.null(err) && classic && identical(input$diagnostic_pathway %||% "individual", "sample_pool")) {
      err <- check_pct(input$g_pool_sens_pct, "Pool-test sensitivity")
      err <- err %||% check_pct(input$g_pool_spec_pct, "Pool-test specificity")
    }
    if (is.null(err) && bulk_milk_enabled_input()) {
      err <- check_pct(input$g_bulk_sens_pct, "Bulk-milk sensitivity")
      err <- err %||% check_pct(input$g_bulk_spec_pct, "Bulk-milk specificity")
    }
    if (is.null(err)) {
      err <- check_pct(input$g_test2_sens_pct, "Individual Test 2 sensitivity")
      err <- err %||% check_pct(input$g_test2_spec_pct, "Individual Test 2 specificity")
    }

    if (is.null(err)) err <- check_nonnegative(input$g_cost_test1, "Primary-test cost")
    if (is.null(err)) err <- check_nonnegative(input$g_cost_bulk_milk, "Bulk-milk-test cost")
    if (is.null(err)) err <- check_nonnegative(input$g_cost_test2, "Test-2 cost")
    if (is.null(err)) err <- check_nonnegative(input$g_cost_vet_transport, "Veterinary travel cost")
    if (is.null(err)) err <- check_nonnegative(input$g_cost_sample_collection, "Sampling cost")
    if (is.null(err)) err <- check_nonnegative(input$g_cost_bovine_slaughtered, "Diagnostic culling cost/value")

    if (is.null(err)) {
      seed <- parse_guided_number(input$g_master_seed)
      if (!is.finite(seed) || seed < 1 || seed > 2000000000 || seed != floor(seed)) {
        err <- "Random seed must be an integer between 1 and 2,000,000,000."
      }
    }
    err
  })

  sync_guided_values_now <- function() {
    if (!identical(as.character(input$app_mode %||% ""), "guided")) return(invisible(NULL))

    # Simplified scope: disable advanced-only model mechanisms explicitly.
    updateCheckboxInput(session, "enable_risk_filter", value = FALSE)
    updateCheckboxInput(session, "consider_slaughter", value = FALSE)
    updateCheckboxInput(session, "enable_repopulation", value = FALSE)
    updateCheckboxInput(session, "exclude_belgian_fattening_0151", value = FALSE)
    updateCheckboxInput(session, "keep_detailed_selection_log", value = FALSE)
    updateCheckboxInput(session, "collect_timing_profile", value = FALSE)
    updateNumericInput(session, "rep_workers", value = BOVINE_REP_WORKERS_DEFAULT)
    updateSelectInput(session, "slaughter_se_age_mode", selected = "global")
    updateSelectInput(session, "slaughter_sp_age_mode", selected = "global")

    # All scientific distributions used in Simplified mode are fixed values.
    for (id in c(
      "herd_prev_dist", "within_prev_dist", "wh_growth_dist",
      "sens_test1_dist", "spec_test1_dist", "pool_sens_dist", "pool_spec_dist",
      "bulk_milk_sens_dist", "bulk_milk_spec_dist", "sens_test2_dist", "spec_test2_dist"
    )) updateSelectInput(session, id, selected = "fixe")
    updateSelectInput(session, "cost_bovine_slaughtered_dist", selected = "fixe")

    set_fixed_distribution_value <- function(central_id, min_id, max_id, value) {
      if (!is.finite(value)) return(invisible(NULL))
      # min/max may still exist while a previous non-deterministic UI is being
      # replaced. Setting them too prevents stale advanced values from affecting
      # any transitional validation state; the engine ultimately uses central_id.
      updateNumericInput(session, central_id, value = value)
      updateNumericInput(session, min_id, value = value)
      updateNumericInput(session, max_id, value = value)
      invisible(NULL)
    }

    # Fixed epidemiological parameters.
    set_fixed_distribution_value("herd_prev_central", "herd_prev_min", "herd_prev_max", guided_percent_value(input$g_herd_prev_pct))
    set_fixed_distribution_value("within_prev_central", "min_within", "max_within", guided_percent_value(input$g_within_prev_pct))
    set_fixed_distribution_value("wh_growth_central", "wh_growth_min", "wh_growth_max", guided_percent_value(input$g_wh_growth_pct))

    # Fixed diagnostic parameters.
    fixed_values <- list(
      list("sens_central_test1", "sens_min_test1", "sens_max_test1", guided_percent_value(input$g_test1_sens_pct)),
      list("spec_central_test1", "spec_min_test1", "spec_max_test1", guided_percent_value(input$g_test1_spec_pct)),
      list("pool_sens_central", "pool_sens_min", "pool_sens_max", guided_percent_value(input$g_pool_sens_pct)),
      list("pool_spec_central", "pool_spec_min", "pool_spec_max", guided_percent_value(input$g_pool_spec_pct)),
      list("bulk_milk_sens_central", "bulk_milk_sens_min", "bulk_milk_sens_max", guided_percent_value(input$g_bulk_sens_pct)),
      list("bulk_milk_spec_central", "bulk_milk_spec_min", "bulk_milk_spec_max", guided_percent_value(input$g_bulk_spec_pct)),
      list("sens_central_test2", "sens_min_test2", "sens_max_test2", guided_percent_value(input$g_test2_sens_pct)),
      list("spec_central_test2", "spec_min_test2", "spec_max_test2", guided_percent_value(input$g_test2_spec_pct))
    )
    for (z in fixed_values) {
      value <- suppressWarnings(as.numeric(z[[4L]]))
      set_fixed_distribution_value(z[[1L]], z[[2L]], z[[3L]], value)
    }

    # Fixed economics and reproducibility.
    updateSelectInput(session, "currency_choice", selected = input$g_currency_choice %||% "EUR")
    updateNumericInput(session, "cost_test1", value = if (is.finite(parse_guided_number(input$g_cost_test1))) parse_guided_number(input$g_cost_test1) else 0)
    updateNumericInput(session, "cost_bulk_milk", value = if (is.finite(parse_guided_number(input$g_cost_bulk_milk))) parse_guided_number(input$g_cost_bulk_milk) else 0)
    updateNumericInput(session, "cost_test2", value = if (is.finite(parse_guided_number(input$g_cost_test2))) parse_guided_number(input$g_cost_test2) else 0)
    updateNumericInput(session, "cost_vet_transport", value = if (is.finite(parse_guided_number(input$g_cost_vet_transport))) parse_guided_number(input$g_cost_vet_transport) else 0)
    updateNumericInput(session, "cost_sample_collection", value = if (is.finite(parse_guided_number(input$g_cost_sample_collection))) parse_guided_number(input$g_cost_sample_collection) else 0)
    updateNumericInput(session, "cost_bovine_slaughtered", value = if (is.finite(parse_guided_number(input$g_cost_bovine_slaughtered))) parse_guided_number(input$g_cost_bovine_slaughtered) else 0)
    seed <- parse_guided_number(input$g_master_seed)
    if (is.finite(seed)) updateNumericInput(session, "master_seed", value = seed)
    invisible(NULL)
  }

  schedule_guided_sync <- function() {
    # This function is only called from reactive observers. Do not defer a call
    # that reads input$... through session$onFlushed(): flush callbacks are not
    # reactive consumers and would raise "Can't access reactive value ...".
    # The guided synchronisation observer below already retries every 250 ms
    # until all dynamically rendered deterministic controls match.
    sync_guided_values_now()
    invisible(NULL)
  }

  observeEvent(input$app_mode, {
    if (identical(as.character(input$app_mode %||% ""), "guided")) schedule_guided_sync()
  }, ignoreInit = TRUE)

  observeEvent(list(
    input$g_herd_prev_pct, input$g_within_prev_pct, input$g_wh_growth_pct,
    input$g_test1_sens_pct, input$g_test1_spec_pct,
    input$g_pool_sens_pct, input$g_pool_spec_pct,
    input$g_bulk_sens_pct, input$g_bulk_spec_pct,
    input$g_test2_sens_pct, input$g_test2_spec_pct,
    input$g_currency_choice, input$g_cost_test1, input$g_cost_bulk_milk,
    input$g_cost_test2, input$g_cost_vet_transport, input$g_cost_sample_collection,
    input$g_cost_bovine_slaughtered, input$g_master_seed,
    input$surveillance_program, input$diagnostic_pathway
  ), {
    if (identical(as.character(input$app_mode %||% ""), "guided")) schedule_guided_sync()
  }, ignoreInit = TRUE)

  distribution_param_ui <- function(dist, min_id, central_id, max_id, kappa_id = NULL,
                                    min_value, central_value, max_value, step = 0.001, kappa_value = 40,
                                    lower_bound = 0) {
    if (identical(dist, "fixe")) {
      return(numericInput(central_id, "Deterministic value", value = central_value, min = lower_bound, max = 1, step = step))
    }
    if (identical(dist, "uniforme")) {
      return(tagList(
        numericInput(min_id, "Minimum", value = min_value, min = lower_bound, max = 1, step = step),
        numericInput(max_id, "Maximum", value = max_value, min = lower_bound, max = 1, step = step)
      ))
    }
    if (identical(dist, "triangulaire") || identical(dist, "betapert")) {
      return(tagList(
        numericInput(min_id, "Minimum", value = min_value, min = lower_bound, max = 1, step = step),
        numericInput(central_id, "Most likely value", value = central_value, min = lower_bound, max = 1, step = step),
        numericInput(max_id, "Maximum", value = max_value, min = lower_bound, max = 1, step = step)
      ))
    }
    if (identical(dist, "beta")) {
      return(tagList(
        numericInput(min_id, "Lower bound", value = min_value, min = lower_bound, max = 1, step = step),
        numericInput(central_id, "Expected mean", value = central_value, min = lower_bound, max = 1, step = step),
        numericInput(max_id, "Upper bound", value = max_value, min = lower_bound, max = 1, step = step),
        numericInput(kappa_id, "Beta concentration", value = kappa_value, min = 2, max = 1000, step = 1)
      ))
    }
    tags$p("Unknown distribution.", style = "color:#b00020;")
  }

  output$herd_prev_params_ui <- renderUI({
    distribution_param_ui(input$herd_prev_dist, "herd_prev_min", "herd_prev_central", "herd_prev_max", "herd_prev_kappa", min_value = 0.0005, central_value = 0.00075, max_value = 0.0010, step = 0.0001, kappa_value = 40)
  })
  output$within_prev_params_ui <- renderUI({
    distribution_param_ui(input$within_prev_dist, "min_within", "within_prev_central", "max_within", "within_prev_kappa", min_value = 0.02, central_value = 0.08, max_value = 0.20, step = 0.01, kappa_value = 30, lower_bound = 1e-9)
  })
  output$wh_growth_params_ui <- renderUI({
    distribution_param_ui(input$wh_growth_dist, "wh_growth_min", "wh_growth_central", "wh_growth_max", "wh_growth_kappa", min_value = 0.02, central_value = 0.05, max_value = 0.08, step = 0.01, kappa_value = 30)
  })
  output$slaughter_sens_params_ui <- renderUI({
    distribution_param_ui(input$slaughter_sens_dist, "min_sens_slaughter", "mean_sens_slaughter", "max_sens_slaughter", "slaughter_sens_kappa", min_value = 0, central_value = 0.10, max_value = 0.25, step = 0.01, kappa_value = 30)
  })
  output$slaughter_spec_params_ui <- renderUI({
    distribution_param_ui(input$slaughter_spec_dist, "min_spec_slaughter", "mean_spec_slaughter", "max_spec_slaughter", "slaughter_spec_kappa", min_value = 0.98, central_value = 0.99, max_value = 1.00, step = 0.001, kappa_value = 80)
  })
  slaughter_age_distribution_cell <- function(dist, prefix, min_value, central_value, max_value, step, kappa_value) {
    if (identical(dist, "fixe")) {
      return(numericInput(paste0(prefix, "_central"), "Value", value = central_value, min = 0, max = 1, step = step, width = "115px"))
    }
    if (identical(dist, "uniforme")) {
      return(tagList(
        numericInput(paste0(prefix, "_min"), "Min", value = min_value, min = 0, max = 1, step = step, width = "115px"),
        numericInput(paste0(prefix, "_max"), "Max", value = max_value, min = 0, max = 1, step = step, width = "115px")
      ))
    }
    if (identical(dist, "triangulaire") || identical(dist, "betapert")) {
      return(tagList(
        numericInput(paste0(prefix, "_min"), "Min", value = min_value, min = 0, max = 1, step = step, width = "115px"),
        numericInput(paste0(prefix, "_central"), "Mode", value = central_value, min = 0, max = 1, step = step, width = "115px"),
        numericInput(paste0(prefix, "_max"), "Max", value = max_value, min = 0, max = 1, step = step, width = "115px")
      ))
    }
    if (identical(dist, "beta")) {
      return(tagList(
        numericInput(paste0(prefix, "_min"), "Lower bound", value = min_value, min = 0, max = 1, step = step, width = "115px"),
        numericInput(paste0(prefix, "_central"), "Mean", value = central_value, min = 0, max = 1, step = step, width = "115px"),
        numericInput(paste0(prefix, "_max"), "Upper bound", value = max_value, min = 0, max = 1, step = step, width = "115px"),
        numericInput(paste0(prefix, "_kappa"), "Kappa", value = kappa_value, min = 2, max = 1000, step = 1, width = "115px")
      ))
    }
    tags$p("Unknown distribution.", style = "color:#b00020;")
  }

  output$slaughter_age_perf_ui <- renderUI({
    se_mode <- input$slaughter_se_age_mode %||% "global"
    sp_mode <- input$slaughter_sp_age_mode %||% "global"
    req(se_mode %in% c("global", "age"), sp_mode %in% c("global", "age"))
    req(se_mode == "age" || sp_mode == "age")
    req(input$slaughter_sens_dist, input$slaughter_spec_dist)

    tags$table(
      class = "table table-bordered table-striped",
      style = "width:100%;",
      tags$thead(
        tags$tr(
          tags$th("Age class", style = "width:18%;"),
          tags$th(paste0("Sensitivity (", format_distribution_label(input$slaughter_sens_dist), ")"), style = "width:41%;"),
          tags$th(paste0("Specificity (", format_distribution_label(input$slaughter_spec_dist), ")"), style = "width:41%;")
        )
      ),
      tags$tbody(
        lapply(SLAUGHTER_AGE_KEYS, function(key) {
          se_cell <- if (identical(se_mode, "age")) {
            slaughter_age_distribution_cell(
              input$slaughter_sens_dist,
              paste0("slaughter_se_", key),
              min_value = 0, central_value = 0.10, max_value = 0.25,
              step = 0.01, kappa_value = 30
            )
          } else {
            tags$span("Global — parameters above")
          }

          sp_cell <- if (identical(sp_mode, "age")) {
            slaughter_age_distribution_cell(
              input$slaughter_spec_dist,
              paste0("slaughter_sp_", key),
              min_value = 0.98, central_value = 0.99, max_value = 1.00,
              step = 0.001, kappa_value = 80
            )
          } else {
            tags$span("Global — parameters above")
          }

          tags$tr(
            tags$td(tags$strong(SLAUGHTER_AGE_LABELS[[key]]), style = "vertical-align:middle;"),
            tags$td(se_cell),
            tags$td(sp_cell)
          )
        })
      )
    )
  })
  output$sens_test1_params_ui <- renderUI({
    distribution_param_ui(input$sens_test1_dist, "sens_min_test1", "sens_central_test1", "sens_max_test1", "sens_kappa_test1", min_value = 0.574, central_value = 0.654, max_value = 0.734, step = 0.001, kappa_value = 40)
  })
  output$spec_test1_params_ui <- renderUI({
    distribution_param_ui(input$spec_test1_dist, "spec_min_test1", "spec_central_test1", "spec_max_test1", "spec_kappa_test1", min_value = 0.998, central_value = 0.9982, max_value = 0.9984, step = 0.0001, kappa_value = 80)
  })
  output$pool_sens_params_ui <- renderUI({
    distribution_param_ui(input$pool_sens_dist, "pool_sens_min", "pool_sens_central", "pool_sens_max", "pool_sens_kappa", min_value = 0, central_value = 0.5, max_value = 1, step = 0.001, kappa_value = 40)
  })
  output$pool_spec_params_ui <- renderUI({
    distribution_param_ui(input$pool_spec_dist, "pool_spec_min", "pool_spec_central", "pool_spec_max", "pool_spec_kappa", min_value = 0, central_value = 0.5, max_value = 1, step = 0.001, kappa_value = 40)
  })
  output$bulk_milk_sens_params_ui <- renderUI({
    distribution_param_ui(input$bulk_milk_sens_dist, "bulk_milk_sens_min", "bulk_milk_sens_central", "bulk_milk_sens_max", "bulk_milk_sens_kappa", min_value = 0, central_value = 0.5, max_value = 1, step = 0.001, kappa_value = 40)
  })
  output$bulk_milk_spec_params_ui <- renderUI({
    distribution_param_ui(input$bulk_milk_spec_dist, "bulk_milk_spec_min", "bulk_milk_spec_central", "bulk_milk_spec_max", "bulk_milk_spec_kappa", min_value = 0, central_value = 0.5, max_value = 1, step = 0.001, kappa_value = 40)
  })
  output$sens_test2_params_ui <- renderUI({
    distribution_param_ui(input$sens_test2_dist, "sens_min_test2", "sens_central_test2", "sens_max_test2", "sens_kappa_test2", min_value = 0.189, central_value = 0.405, max_value = 0.622, step = 0.001, kappa_value = 25)
  })
  output$spec_test2_params_ui <- renderUI({
    distribution_param_ui(input$spec_test2_dist, "spec_min_test2", "spec_central_test2", "spec_max_test2", "spec_kappa_test2", min_value = 0.99, central_value = 0.99, max_value = 0.99, step = 0.001, kappa_value = 80)
  })
  output$currency_selected_ui <- renderUI({
    code <- resolve_currency_code(input$currency_choice %||% "EUR")
    tags$div(class = "plain-help", tags$strong("Selected currency: "), code)
  })

  output$cost_bovine_slaughtered_params_ui <- renderUI({
    if (identical(input$cost_bovine_slaughtered_dist, "normal_pos")) {
      tagList(
        numericInput("cost_bovine_slaughtered_mean", "Mean of the normal distribution before truncation", value = 0, min = 0, step = 1),
        numericInput("cost_bovine_slaughtered_sd", "Standard deviation", value = 0, min = 0, step = 1),
        helpText("An independent cost is drawn for each slaughtered animal. The draw follows a normal distribution truncated at 0 by rejection of negative values. The entered mean is the mean of the untruncated normal distribution and is not necessarily the final mean of individual costs.")
      )
    } else {
      numericInput("cost_bovine_slaughtered", "Deterministic price per animal", value = 0, min = 0, step = 1)
    }
  })


  # Certains réglages sont conditionnellement masqués dans l'interface
  # (par exemple les paramètres abattoir selon l'âge). On garde leurs renderUI
  # actifs afin que les inputs nécessaires restent cohérents lors des changements.
  for (output_id in c(
    "herd_prev_params_ui",
    "within_prev_params_ui",
    "wh_growth_params_ui",
    "slaughter_sens_params_ui",
    "slaughter_spec_params_ui",
    "slaughter_age_perf_ui",
    "sens_test1_params_ui",
    "spec_test1_params_ui",
    "pool_sens_params_ui",
    "pool_spec_params_ui",
    "bulk_milk_sens_params_ui",
    "bulk_milk_spec_params_ui",
    "sens_test2_params_ui",
    "spec_test2_params_ui",
    "cost_bovine_slaughtered_params_ui",
    "currency_selected_ui"
  )) {
    outputOptions(output, output_id, suspendWhenHidden = FALSE)
  }

  params <- reactive({
    degenerate_bound <- function(dist, bound_value, central_value) {
      if (identical(as.character(dist %||% ""), "fixe")) as.numeric(central_value) else bound_value
    }

    age_se_min <- setNames(vapply(SLAUGHTER_AGE_KEYS, function(key) as.numeric(input[[paste0("slaughter_se_", key, "_min")]] %||% 0), numeric(1)), SLAUGHTER_AGE_KEYS)
    age_se_central <- setNames(vapply(SLAUGHTER_AGE_KEYS, function(key) as.numeric(input[[paste0("slaughter_se_", key, "_central")]] %||% 0.10), numeric(1)), SLAUGHTER_AGE_KEYS)
    age_se_max <- setNames(vapply(SLAUGHTER_AGE_KEYS, function(key) as.numeric(input[[paste0("slaughter_se_", key, "_max")]] %||% 0.25), numeric(1)), SLAUGHTER_AGE_KEYS)
    age_se_kappa <- setNames(vapply(SLAUGHTER_AGE_KEYS, function(key) as.numeric(input[[paste0("slaughter_se_", key, "_kappa")]] %||% 30), numeric(1)), SLAUGHTER_AGE_KEYS)

    age_sp_min <- setNames(vapply(SLAUGHTER_AGE_KEYS, function(key) as.numeric(input[[paste0("slaughter_sp_", key, "_min")]] %||% 0.98), numeric(1)), SLAUGHTER_AGE_KEYS)
    age_sp_central <- setNames(vapply(SLAUGHTER_AGE_KEYS, function(key) as.numeric(input[[paste0("slaughter_sp_", key, "_central")]] %||% 0.99), numeric(1)), SLAUGHTER_AGE_KEYS)
    age_sp_max <- setNames(vapply(SLAUGHTER_AGE_KEYS, function(key) as.numeric(input[[paste0("slaughter_sp_", key, "_max")]] %||% 1.00), numeric(1)), SLAUGHTER_AGE_KEYS)
    age_sp_kappa <- setNames(vapply(SLAUGHTER_AGE_KEYS, function(key) as.numeric(input[[paste0("slaughter_sp_", key, "_kappa")]] %||% 80), numeric(1)), SLAUGHTER_AGE_KEYS)

    if (identical(input$slaughter_sens_dist %||% "uniforme", "fixe")) {
      age_se_min <- age_se_central
      age_se_max <- age_se_central
    }
    if (identical(input$slaughter_spec_dist %||% "uniforme", "fixe")) {
      age_sp_min <- age_sp_central
      age_sp_max <- age_sp_central
    }

    list(
      n_rep = input$n_rep, n_years = input$n_years,
      rep_workers = as.integer(input$rep_workers %||% BOVINE_REP_WORKERS_DEFAULT),
      keep_detailed_selection_log = isTRUE(input$keep_detailed_selection_log),
      collect_timing_profile = isTRUE(input$collect_timing_profile),
      performance_log_max_reps = 1000L,
      group_divisor = if (classic_testing_enabled_input()) input$group_divisor else 1L,
      enable_repopulation = isTRUE(input$enable_repopulation),
      repopulation_delay_years = as.integer(input$repopulation_delay_years %||% 1L),
      diagnostic_pathway = input$diagnostic_pathway %||% "individual",
      test_strategy = if (identical(input$diagnostic_pathway %||% "individual", "individual")) input$test_strategy %||% "series" else "series",
      enable_risk_filter = isTRUE(input$enable_risk_filter),
      risk_logic = input$risk_logic %||% "and",
      risk_use_herd_size = isTRUE(input$risk_use_herd_size),
      risk_herd_size_min = as.numeric(input$risk_herd_size_min %||% 0),
      risk_herd_size_max = as.numeric(input$risk_herd_size_max %||% 1000000),
      risk_use_animals_received = isTRUE(input$risk_use_animals_received),
      risk_animals_received_min = as.integer(input$risk_animals_received_min %||% 1L),
      risk_use_inbound_movements = isTRUE(input$risk_use_inbound_movements),
      risk_inbound_movements_min = as.integer(input$risk_inbound_movements_min %||% 1L),
      risk_use_supplier_herds = isTRUE(input$risk_use_supplier_herds),
      risk_supplier_herds_min = as.integer(input$risk_supplier_herds_min %||% 1L),
      surveillance_program = surveillance_program_input(),
      enable_bulk_milk = bulk_milk_enabled_input(),
      bulk_milk_program_mode = as.character(bulk_milk_program_mode_input()),
      bulk_milk_annual_percent = as.numeric(input$bulk_milk_annual_percent %||% 20),
      dairy_identification_source = input$dairy_identification_source %||% "inventory_category",
      dairy_category_value = input$dairy_category_value %||% "",
      test1_sampling_mode = input$test1_sampling_mode %||% "fixed",
      test1_sample_n = input$test1_sample_n %||% 20,
      test1_sample_percent = input$test1_sample_percent %||% 100,
      sample_pool_size = as.integer(input$sample_pool_size %||% 5L),
      bulk_followup_sampling_mode = input$bulk_followup_sampling_mode %||% "all",
      bulk_followup_sample_n = input$bulk_followup_sample_n %||% 20,
      bulk_followup_sample_percent = input$bulk_followup_sample_percent %||% 100,
      test_age_min_days = as.integer(round(as.numeric(input$test_age_min_days %||% 1))),
      test_age_no_max = isTRUE(input$test_age_no_max %||% TRUE),
      test_age_max_years = if (isTRUE(input$test_age_no_max %||% TRUE)) NA_real_ else as.numeric(input$test_age_max_years %||% 15),
      test_age_max_days = if (isTRUE(input$test_age_no_max %||% TRUE)) .Machine$integer.max else as.integer(round(365.25 * as.numeric(input$test_age_max_years %||% 15))),
      master_seed = input$master_seed,
      use_movements = if (identical(as.character(input$app_mode %||% ""), "guided")) isTRUE(input$guided_use_movements) else TRUE,
      inventory_reference_date = as.character(input$inventory_reference_date %||% Sys.Date()),
      inventory_herd_col = input$inventory_herd_col %||% "",
      inventory_birth_col = input$inventory_birth_col %||% "",
      inventory_animal_col = input$inventory_animal_col %||% "",
      inventory_category_col = input$inventory_category_col %||% "",
      dairy_herd_col = input$dairy_herd_col %||% "",
      movement_source_col = input$movement_source_col %||% "",
      movement_destination_col = input$movement_destination_col %||% "",
      movement_year_col = input$movement_year_col %||% "",
      movement_n_col = input$movement_n_col %||% "",
      exclusion_herd_col = input$exclusion_herd_col %||% "",
      exclude_belgian_fattening_0151 = isTRUE(input$exclude_belgian_fattening_0151),
      slaughter_herd_col = input$slaughter_herd_col %||% "",
      slaughter_year_col = input$slaughter_year_col %||% "",
      slaughter_total_col = input$slaughter_total_col %||% "",
      herd_prev_dist = input$herd_prev_dist,
      herd_prev_min = degenerate_bound(input$herd_prev_dist, input$herd_prev_min, input$herd_prev_central), herd_prev_central = input$herd_prev_central,
      herd_prev_max = degenerate_bound(input$herd_prev_dist, input$herd_prev_max, input$herd_prev_central), herd_prev_kappa = input$herd_prev_kappa,
      within_prev_dist = input$within_prev_dist,
      min_within = degenerate_bound(input$within_prev_dist, input$min_within, input$within_prev_central), within_prev_central = input$within_prev_central,
      max_within = degenerate_bound(input$within_prev_dist, input$max_within, input$within_prev_central), within_prev_kappa = input$within_prev_kappa,
      wh_growth_dist = input$wh_growth_dist,
      wh_growth_min = degenerate_bound(input$wh_growth_dist, input$wh_growth_min, input$wh_growth_central), wh_growth_central = input$wh_growth_central,
      wh_growth_max = degenerate_bound(input$wh_growth_dist, input$wh_growth_max, input$wh_growth_central), wh_growth_kappa = input$wh_growth_kappa,

      consider_slaughter = isTRUE(input$consider_slaughter),
      slaughter_se_age_mode = input$slaughter_se_age_mode %||% "global",
      slaughter_sp_age_mode = input$slaughter_sp_age_mode %||% "global",
      slaughter_age_se_min = age_se_min,
      slaughter_age_se_central = age_se_central,
      slaughter_age_se_max = age_se_max,
      slaughter_age_se_kappa = age_se_kappa,
      slaughter_age_sp_min = age_sp_min,
      slaughter_age_sp_central = age_sp_central,
      slaughter_age_sp_max = age_sp_max,
      slaughter_age_sp_kappa = age_sp_kappa,
      slaughter_sens_dist = input$slaughter_sens_dist %||% "uniforme",
      mean_sens_slaughter = input$mean_sens_slaughter %||% 0.10,
      min_sens_slaughter = degenerate_bound(input$slaughter_sens_dist, input$min_sens_slaughter %||% 0, input$mean_sens_slaughter %||% 0.10),
      max_sens_slaughter = degenerate_bound(input$slaughter_sens_dist, input$max_sens_slaughter %||% 0.25, input$mean_sens_slaughter %||% 0.10),
      slaughter_sens_kappa = input$slaughter_sens_kappa %||% 30,
      slaughter_spec_dist = input$slaughter_spec_dist %||% "uniforme",
      mean_spec_slaughter = input$mean_spec_slaughter %||% 0.99,
      min_spec_slaughter = degenerate_bound(input$slaughter_spec_dist, input$min_spec_slaughter %||% 0.98, input$mean_spec_slaughter %||% 0.99),
      max_spec_slaughter = degenerate_bound(input$slaughter_spec_dist, input$max_spec_slaughter %||% 1.00, input$mean_spec_slaughter %||% 0.99),
      slaughter_spec_kappa = input$slaughter_spec_kappa %||% 80,
      slaughter_summary_stat = input$slaughter_summary_stat %||% "iqr",

      sens_test1_dist = input$sens_test1_dist,
      sens_min_test1 = degenerate_bound(input$sens_test1_dist, input$sens_min_test1, input$sens_central_test1), sens_central_test1 = input$sens_central_test1, sens_max_test1 = degenerate_bound(input$sens_test1_dist, input$sens_max_test1, input$sens_central_test1),
      sens_kappa_test1 = input$sens_kappa_test1,
      spec_test1_dist = input$spec_test1_dist,
      spec_min_test1 = degenerate_bound(input$spec_test1_dist, input$spec_min_test1, input$spec_central_test1), spec_central_test1 = input$spec_central_test1, spec_max_test1 = degenerate_bound(input$spec_test1_dist, input$spec_max_test1, input$spec_central_test1),
      spec_kappa_test1 = input$spec_kappa_test1,
      pool_sens_dist = input$pool_sens_dist %||% "uniforme",
      pool_sens_min = degenerate_bound(input$pool_sens_dist, input$pool_sens_min %||% 0, input$pool_sens_central %||% 0.5), pool_sens_central = input$pool_sens_central %||% 0.5, pool_sens_max = degenerate_bound(input$pool_sens_dist, input$pool_sens_max %||% 1, input$pool_sens_central %||% 0.5),
      pool_sens_kappa = input$pool_sens_kappa %||% 40,
      pool_spec_dist = input$pool_spec_dist %||% "uniforme",
      pool_spec_min = degenerate_bound(input$pool_spec_dist, input$pool_spec_min %||% 0, input$pool_spec_central %||% 0.5), pool_spec_central = input$pool_spec_central %||% 0.5, pool_spec_max = degenerate_bound(input$pool_spec_dist, input$pool_spec_max %||% 1, input$pool_spec_central %||% 0.5),
      pool_spec_kappa = input$pool_spec_kappa %||% 40,
      bulk_milk_sens_dist = input$bulk_milk_sens_dist %||% "uniforme",
      bulk_milk_sens_min = degenerate_bound(input$bulk_milk_sens_dist, input$bulk_milk_sens_min %||% 0, input$bulk_milk_sens_central %||% 0.5), bulk_milk_sens_central = input$bulk_milk_sens_central %||% 0.5, bulk_milk_sens_max = degenerate_bound(input$bulk_milk_sens_dist, input$bulk_milk_sens_max %||% 1, input$bulk_milk_sens_central %||% 0.5),
      bulk_milk_sens_kappa = input$bulk_milk_sens_kappa %||% 40,
      bulk_milk_spec_dist = input$bulk_milk_spec_dist %||% "uniforme",
      bulk_milk_spec_min = degenerate_bound(input$bulk_milk_spec_dist, input$bulk_milk_spec_min %||% 0, input$bulk_milk_spec_central %||% 0.5), bulk_milk_spec_central = input$bulk_milk_spec_central %||% 0.5, bulk_milk_spec_max = degenerate_bound(input$bulk_milk_spec_dist, input$bulk_milk_spec_max %||% 1, input$bulk_milk_spec_central %||% 0.5),
      bulk_milk_spec_kappa = input$bulk_milk_spec_kappa %||% 40,
      sens_test2_dist = input$sens_test2_dist,
      sens_min_test2 = degenerate_bound(input$sens_test2_dist, input$sens_min_test2, input$sens_central_test2), sens_central_test2 = input$sens_central_test2, sens_max_test2 = degenerate_bound(input$sens_test2_dist, input$sens_max_test2, input$sens_central_test2),
      sens_kappa_test2 = input$sens_kappa_test2,
      spec_test2_dist = input$spec_test2_dist,
      spec_min_test2 = degenerate_bound(input$spec_test2_dist, input$spec_min_test2, input$spec_central_test2), spec_central_test2 = input$spec_central_test2, spec_max_test2 = degenerate_bound(input$spec_test2_dist, input$spec_max_test2, input$spec_central_test2),
      spec_kappa_test2 = input$spec_kappa_test2,
      currency_choice = input$currency_choice %||% "EUR",
      currency_code = resolve_currency_code(input$currency_choice %||% "EUR"),
      cost_test1 = if (classic_testing_enabled_input()) input$cost_test1 else 0,
      cost_bulk_milk = input$cost_bulk_milk %||% 0,
      cost_test2 = input$cost_test2,
      cost_vet_transport = input$cost_vet_transport %||% 0,
      cost_sample_collection = input$cost_sample_collection %||% 0,
      cost_bovine_slaughtered_dist = input$cost_bovine_slaughtered_dist,
      cost_bovine_slaughtered = input$cost_bovine_slaughtered,
      cost_bovine_slaughtered_mean = input$cost_bovine_slaughtered_mean,
      cost_bovine_slaughtered_sd = input$cost_bovine_slaughtered_sd,
      cost_summary_stat = input$cost_summary_stat
    )
  })

  # Hidden dynamic scientific controls must still have concrete values before a run.
  # This avoids a race where a user could click Run while a renderUI is still being
  # initialised in Simplified mode.
  scalar_finite_input <- function(x) {
    !is.null(x) && length(x) == 1L && is.finite(suppressWarnings(as.numeric(x)))
  }

  distribution_inputs_ready <- function(dist, min_val, central_val, max_val, kappa_val = NULL) {
    dist <- as.character(dist %||% "")
    if (!(dist %in% c("fixe", "uniforme", "triangulaire", "betapert", "beta"))) return(FALSE)
    if (identical(dist, "fixe")) return(scalar_finite_input(central_val))
    if (identical(dist, "uniforme")) return(scalar_finite_input(min_val) && scalar_finite_input(max_val))
    if (dist %in% c("triangulaire", "betapert")) {
      return(scalar_finite_input(min_val) && scalar_finite_input(central_val) && scalar_finite_input(max_val))
    }
    scalar_finite_input(min_val) && scalar_finite_input(central_val) &&
      scalar_finite_input(max_val) && scalar_finite_input(kappa_val)
  }

  scientific_inputs_ready <- reactive({
    ok <- distribution_inputs_ready(
      input$herd_prev_dist, input$herd_prev_min, input$herd_prev_central,
      input$herd_prev_max, input$herd_prev_kappa
    ) && distribution_inputs_ready(
      input$within_prev_dist, input$min_within, input$within_prev_central,
      input$max_within, input$within_prev_kappa
    ) && distribution_inputs_ready(
      input$wh_growth_dist, input$wh_growth_min, input$wh_growth_central,
      input$wh_growth_max, input$wh_growth_kappa
    )
    if (!ok) return(FALSE)

    if (classic_testing_enabled_input()) {
      if (identical(input$diagnostic_pathway %||% "individual", "sample_pool")) {
        ok <- distribution_inputs_ready(
          input$pool_sens_dist, input$pool_sens_min, input$pool_sens_central,
          input$pool_sens_max, input$pool_sens_kappa
        ) && distribution_inputs_ready(
          input$pool_spec_dist, input$pool_spec_min, input$pool_spec_central,
          input$pool_spec_max, input$pool_spec_kappa
        )
      } else {
        ok <- distribution_inputs_ready(
          input$sens_test1_dist, input$sens_min_test1, input$sens_central_test1,
          input$sens_max_test1, input$sens_kappa_test1
        ) && distribution_inputs_ready(
          input$spec_test1_dist, input$spec_min_test1, input$spec_central_test1,
          input$spec_max_test1, input$spec_kappa_test1
        )
      }
      if (!ok) return(FALSE)
    }

    if (bulk_milk_enabled_input()) {
      ok <- distribution_inputs_ready(
        input$bulk_milk_sens_dist, input$bulk_milk_sens_min, input$bulk_milk_sens_central,
        input$bulk_milk_sens_max, input$bulk_milk_sens_kappa
      ) && distribution_inputs_ready(
        input$bulk_milk_spec_dist, input$bulk_milk_spec_min, input$bulk_milk_spec_central,
        input$bulk_milk_spec_max, input$bulk_milk_spec_kappa
      )
      if (!ok) return(FALSE)
    }

    ok <- distribution_inputs_ready(
      input$sens_test2_dist, input$sens_min_test2, input$sens_central_test2,
      input$sens_max_test2, input$sens_kappa_test2
    ) && distribution_inputs_ready(
      input$spec_test2_dist, input$spec_min_test2, input$spec_central_test2,
      input$spec_max_test2, input$spec_kappa_test2
    )
    if (!ok) return(FALSE)

    if (isTRUE(input$consider_slaughter)) {
      se_age <- identical(input$slaughter_se_age_mode %||% "global", "age")
      sp_age <- identical(input$slaughter_sp_age_mode %||% "global", "age")

      if (se_age) {
        for (key in SLAUGHTER_AGE_KEYS) {
          if (!distribution_inputs_ready(
            input$slaughter_sens_dist,
            input[[paste0("slaughter_se_", key, "_min")]],
            input[[paste0("slaughter_se_", key, "_central")]],
            input[[paste0("slaughter_se_", key, "_max")]],
            input[[paste0("slaughter_se_", key, "_kappa")]]
          )) return(FALSE)
        }
      } else if (!distribution_inputs_ready(
        input$slaughter_sens_dist, input$min_sens_slaughter,
        input$mean_sens_slaughter, input$max_sens_slaughter,
        input$slaughter_sens_kappa
      )) return(FALSE)

      if (sp_age) {
        for (key in SLAUGHTER_AGE_KEYS) {
          if (!distribution_inputs_ready(
            input$slaughter_spec_dist,
            input[[paste0("slaughter_sp_", key, "_min")]],
            input[[paste0("slaughter_sp_", key, "_central")]],
            input[[paste0("slaughter_sp_", key, "_max")]],
            input[[paste0("slaughter_sp_", key, "_kappa")]]
          )) return(FALSE)
        }
      } else if (!distribution_inputs_ready(
        input$slaughter_spec_dist, input$min_spec_slaughter,
        input$mean_spec_slaughter, input$max_spec_slaughter,
        input$slaughter_spec_kappa
      )) return(FALSE)
    }

    if (identical(input$cost_bovine_slaughtered_dist %||% "fixe", "normal_pos")) {
      if (!scalar_finite_input(input$cost_bovine_slaughtered_mean) ||
          !scalar_finite_input(input$cost_bovine_slaughtered_sd)) return(FALSE)
    } else if (!scalar_finite_input(input$cost_bovine_slaughtered)) {
      return(FALSE)
    }

    TRUE
  })

  guided_sync_ready <- reactive({
    if (!identical(as.character(input$app_mode %||% ""), "guided")) return(TRUE)
    if (!is.null(guided_validation_error())) return(FALSE)

    same_num <- function(a, b, tol = 1e-12) {
      aa <- suppressWarnings(as.numeric(a)); bb <- suppressWarnings(as.numeric(b))
      length(aa) == 1L && length(bb) == 1L && is.finite(aa) && is.finite(bb) && abs(aa - bb) <= tol
    }
    fixed <- function(id) identical(as.character(input[[id]] %||% ""), "fixe")

    required_fixed <- c("herd_prev_dist", "within_prev_dist", "wh_growth_dist", "sens_test2_dist", "spec_test2_dist")
    if (classic_testing_enabled_input()) {
      required_fixed <- c(required_fixed,
        if (identical(input$diagnostic_pathway %||% "individual", "sample_pool")) c("pool_sens_dist", "pool_spec_dist") else c("sens_test1_dist", "spec_test1_dist"))
    }
    if (bulk_milk_enabled_input()) required_fixed <- c(required_fixed, "bulk_milk_sens_dist", "bulk_milk_spec_dist")
    if (!all(vapply(required_fixed, fixed, logical(1)))) return(FALSE)
    if (!identical(as.character(input$cost_bovine_slaughtered_dist %||% ""), "fixe")) return(FALSE)
    if (isTRUE(input$enable_risk_filter) || isTRUE(input$consider_slaughter) || isTRUE(input$enable_repopulation) ||
        isTRUE(input$exclude_belgian_fattening_0151)) return(FALSE)

    if (!same_num(input$herd_prev_central, guided_percent_value(input$g_herd_prev_pct))) return(FALSE)
    if (!same_num(input$within_prev_central, guided_percent_value(input$g_within_prev_pct))) return(FALSE)
    if (!same_num(input$wh_growth_central, guided_percent_value(input$g_wh_growth_pct))) return(FALSE)
    if (!same_num(input$sens_central_test2, guided_percent_value(input$g_test2_sens_pct))) return(FALSE)
    if (!same_num(input$spec_central_test2, guided_percent_value(input$g_test2_spec_pct))) return(FALSE)

    if (classic_testing_enabled_input()) {
      if (identical(input$diagnostic_pathway %||% "individual", "sample_pool")) {
        if (!same_num(input$pool_sens_central, guided_percent_value(input$g_pool_sens_pct))) return(FALSE)
        if (!same_num(input$pool_spec_central, guided_percent_value(input$g_pool_spec_pct))) return(FALSE)
      } else {
        if (!same_num(input$sens_central_test1, guided_percent_value(input$g_test1_sens_pct))) return(FALSE)
        if (!same_num(input$spec_central_test1, guided_percent_value(input$g_test1_spec_pct))) return(FALSE)
      }
    }
    if (bulk_milk_enabled_input()) {
      if (!same_num(input$bulk_milk_sens_central, guided_percent_value(input$g_bulk_sens_pct))) return(FALSE)
      if (!same_num(input$bulk_milk_spec_central, guided_percent_value(input$g_bulk_spec_pct))) return(FALSE)
    }

    if (!identical(as.character(input$currency_choice %||% "EUR"), as.character(input$g_currency_choice %||% "EUR"))) return(FALSE)
    # Use nested lists rather than c(): c(NULL, value) drops NULL and can leave
    # a one-element vector while a dynamic renderUI input is still binding,
    # causing z[[2]] to fail. list(NULL, value) preserves both positions and
    # lets same_num() safely return FALSE until synchronisation is complete.
    cost_pairs <- list(
      list(input$cost_test1, input$g_cost_test1),
      list(input$cost_bulk_milk, input$g_cost_bulk_milk),
      list(input$cost_test2, input$g_cost_test2),
      list(input$cost_vet_transport, input$g_cost_vet_transport),
      list(input$cost_sample_collection, input$g_cost_sample_collection),
      list(input$cost_bovine_slaughtered, input$g_cost_bovine_slaughtered),
      list(input$master_seed, input$g_master_seed)
    )
    costs_ready <- all(vapply(cost_pairs, function(z) same_num(z[[1L]], z[[2L]], tol = 1e-9), logical(1)))
    if (!costs_ready) return(FALSE)

    # Technical/advanced-only controls are explicitly neutralised in Simplified
    # mode as well. They do not alter the scientific scenario, but checking them
    # here prevents a run before the mode transition has fully settled.
    if (isTRUE(input$keep_detailed_selection_log) || isTRUE(input$collect_timing_profile)) return(FALSE)
    workers <- suppressWarnings(as.integer(input$rep_workers %||% NA_integer_))
    if (length(workers) != 1L || !is.finite(workers) || workers != as.integer(BOVINE_REP_WORKERS_DEFAULT)) return(FALSE)
    TRUE
  })

  # Keep synchronising while Simplified mode is active until the dynamically rendered
  # deterministic controls have acknowledged the Simplified values. This closes the
  # client/server timing gap created when a distribution selector changes the
  # structure of a renderUI control (e.g. Uniform -> Deterministic).
  observe({
    if (!identical(as.character(input$app_mode %||% ""), "guided")) return()
    if (!is.null(guided_validation_error())) return()
    if (!isTRUE(guided_sync_ready())) {
      invalidateLater(250, session)
      sync_guided_values_now()
    }
  })

  model_controls_ready <- reactive({
    isTRUE(scientific_inputs_ready()) && isTRUE(guided_sync_ready()) && is.null(guided_validation_error())
  })

  format_scientific_number <- function(x, digits = 4L) {
    num <- suppressWarnings(as.numeric(x))
    if (length(num) != 1L || !is.finite(num)) return("…")
    format(signif(num, digits), trim = TRUE, scientific = FALSE)
  }

  distribution_summary_text <- function(dist, min_val, central_val, max_val, kappa_val = NULL) {
    dist <- as.character(dist %||% "")
    f <- format_scientific_number
    if (identical(dist, "fixe")) return(paste0("Deterministic: ", f(central_val)))
    if (identical(dist, "uniforme")) return(paste0("Uniform [", f(min_val), ", ", f(max_val), "]"))
    if (identical(dist, "triangulaire")) return(paste0("Triangular [", f(min_val), ", mode ", f(central_val), ", ", f(max_val), "]"))
    if (identical(dist, "betapert")) return(paste0("BetaPERT [", f(min_val), ", mode ", f(central_val), ", ", f(max_val), "]"))
    if (identical(dist, "beta")) return(paste0("Beta [", f(min_val), ", mean ", f(central_val), ", ", f(max_val), "]; kappa ", f(kappa_val)))
    "initialising…"
  }

  output$scientific_assumptions_summary_ui <- renderUI({
    if (!isTRUE(scientific_inputs_ready())) {
      return(tags$div(
        class = "status-panel status-warn",
        tags$strong("Scientific controls are initialising."),
        tags$br(),
        "Wait a moment before running the simulation."
      ))
    }

    items <- list(
      tags$li(tags$strong("Herd prevalence at baseline: "), distribution_summary_text(
        input$herd_prev_dist, input$herd_prev_min, input$herd_prev_central, input$herd_prev_max, input$herd_prev_kappa
      )),
      tags$li(tags$strong("Within-herd prevalence in infected herds: "), distribution_summary_text(
        input$within_prev_dist, input$min_within, input$within_prev_central, input$max_within, input$within_prev_kappa
      )),
      tags$li(tags$strong("Annual within-herd progression: "), distribution_summary_text(
        input$wh_growth_dist, input$wh_growth_min, input$wh_growth_central, input$wh_growth_max, input$wh_growth_kappa
      ))
    )

    if (classic_testing_enabled_input()) {
      if (identical(input$diagnostic_pathway %||% "individual", "sample_pool")) {
        items <- c(items, list(
          tags$li(tags$strong("Primary pool-test sensitivity: "), distribution_summary_text(
            input$pool_sens_dist, input$pool_sens_min, input$pool_sens_central, input$pool_sens_max, input$pool_sens_kappa
          )),
          tags$li(tags$strong("Primary pool-test specificity: "), distribution_summary_text(
            input$pool_spec_dist, input$pool_spec_min, input$pool_spec_central, input$pool_spec_max, input$pool_spec_kappa
          ))
        ))
      } else {
        items <- c(items, list(
          tags$li(tags$strong("Test 1 sensitivity: "), distribution_summary_text(
            input$sens_test1_dist, input$sens_min_test1, input$sens_central_test1, input$sens_max_test1, input$sens_kappa_test1
          )),
          tags$li(tags$strong("Test 1 specificity: "), distribution_summary_text(
            input$spec_test1_dist, input$spec_min_test1, input$spec_central_test1, input$spec_max_test1, input$spec_kappa_test1
          ))
        ))
      }
    }

    if (bulk_milk_enabled_input()) {
      items <- c(items, list(
        tags$li(tags$strong("Bulk-milk sensitivity: "), distribution_summary_text(
          input$bulk_milk_sens_dist, input$bulk_milk_sens_min, input$bulk_milk_sens_central, input$bulk_milk_sens_max, input$bulk_milk_sens_kappa
        )),
        tags$li(tags$strong("Bulk-milk specificity: "), distribution_summary_text(
          input$bulk_milk_spec_dist, input$bulk_milk_spec_min, input$bulk_milk_spec_central, input$bulk_milk_spec_max, input$bulk_milk_spec_kappa
        ))
      ))
    }

    items <- c(items, list(
      tags$li(tags$strong("Individual Test 2 sensitivity: "), distribution_summary_text(
        input$sens_test2_dist, input$sens_min_test2, input$sens_central_test2, input$sens_max_test2, input$sens_kappa_test2
      )),
      tags$li(tags$strong("Individual Test 2 specificity: "), distribution_summary_text(
        input$spec_test2_dist, input$spec_min_test2, input$spec_central_test2, input$spec_max_test2, input$spec_kappa_test2
      ))
    ))

    if (isTRUE(input$consider_slaughter)) {
      se_age <- identical(input$slaughter_se_age_mode %||% "global", "age")
      sp_age <- identical(input$slaughter_sp_age_mode %||% "global", "age")
      items <- c(items, list(
        tags$li(
          tags$strong("Slaughterhouse sensitivity: "),
          if (se_age) {
            paste0("age-dependent (", format_distribution_label(input$slaughter_sens_dist), "; four age classes — see Advanced scientific mode)")
          } else {
            distribution_summary_text(
              input$slaughter_sens_dist, input$min_sens_slaughter,
              input$mean_sens_slaughter, input$max_sens_slaughter,
              input$slaughter_sens_kappa
            )
          }
        ),
        tags$li(
          tags$strong("Slaughterhouse specificity: "),
          if (sp_age) {
            paste0("age-dependent (", format_distribution_label(input$slaughter_spec_dist), "; four age classes — see Advanced scientific mode)")
          } else {
            distribution_summary_text(
              input$slaughter_spec_dist, input$min_spec_slaughter,
              input$mean_spec_slaughter, input$max_spec_slaughter,
              input$slaughter_spec_kappa
            )
          }
        )
      ))
    }

    cost_values <- c(
      if (classic_testing_enabled_input()) as.numeric(input$cost_test1 %||% 0) else numeric(0),
      if (bulk_milk_enabled_input()) as.numeric(input$cost_bulk_milk %||% 0) else numeric(0),
      as.numeric(input$cost_test2 %||% 0),
      as.numeric(input$cost_vet_transport %||% 0),
      as.numeric(input$cost_sample_collection %||% 0),
      if (identical(input$cost_bovine_slaughtered_dist %||% "fixe", "fixe")) {
        as.numeric(input$cost_bovine_slaughtered %||% 0)
      } else {
        c(as.numeric(input$cost_bovine_slaughtered_mean %||% 0), as.numeric(input$cost_bovine_slaughtered_sd %||% 0))
      }
    )
    cost_values <- cost_values[is.finite(cost_values)]
    all_costs_zero <- length(cost_values) > 0L && all(abs(cost_values) < .Machine$double.eps)

    broad_default_warning <- FALSE
    warning_text <- character(0)
    if (classic_testing_enabled_input() && identical(input$diagnostic_pathway %||% "individual", "sample_pool") &&
        identical(input$pool_sens_dist, "uniforme") && identical(input$pool_spec_dist, "uniforme") &&
        isTRUE(all.equal(as.numeric(input$pool_sens_min), 0)) && isTRUE(all.equal(as.numeric(input$pool_sens_max), 1)) &&
        isTRUE(all.equal(as.numeric(input$pool_spec_min), 0)) && isTRUE(all.equal(as.numeric(input$pool_spec_max), 1))) {
      broad_default_warning <- TRUE
      warning_text <- c(warning_text, "Pool-test Se/Sp currently use the broad initial Uniform [0,1] values. The original model requires pool-test performance to come from validation data or protocol-specific assumptions.")
    }
    if (bulk_milk_enabled_input() &&
        identical(input$bulk_milk_sens_dist, "uniforme") && identical(input$bulk_milk_spec_dist, "uniforme") &&
        isTRUE(all.equal(as.numeric(input$bulk_milk_sens_min), 0)) && isTRUE(all.equal(as.numeric(input$bulk_milk_sens_max), 1)) &&
        isTRUE(all.equal(as.numeric(input$bulk_milk_spec_min), 0)) && isTRUE(all.equal(as.numeric(input$bulk_milk_spec_max), 1))) {
      broad_default_warning <- TRUE
      warning_text <- c(warning_text, "Bulk-milk Se/Sp currently use the broad initial Uniform [0,1] values. Verify that the entered performance reflects the bulk-milk protocol being studied before interpreting results.")
    }

    tagList(
      tags$ul(items),
      if (broad_default_warning) tags$div(
        class = "status-panel status-warn",
        tags$strong("Diagnostic-performance values require review."),
        tags$br(),
        paste(warning_text, collapse = " "),
        tags$br(),
        "Edit these values in Advanced scientific mode."
      ) else NULL,
      if (all_costs_zero) tags$div(
        class = "status-panel status-warn",
        tags$strong("All configured cost inputs are currently zero."),
        tags$br(),
        "Epidemiological and diagnostic outputs can still be interpreted, but cost charts and cost-based strategy comparisons are not informative until realistic costs are entered."
      ) else tags$div(
        class = "plain-help",
        tags$strong("Cost settings: "),
        paste0("non-zero values are configured in ", resolve_currency_code(input$currency_choice %||% "EUR"), ".")
      )
    )
  })

  # Les résultats doivent toujours correspondre exactement aux fichiers et aux
  # paramètres affichés. Toute modification d'un paramètre de MODELE invalide
  # donc le dernier calcul. Les deux choix de résumé graphique restent purement
  # visuels et ne nécessitent pas de relancer la simulation.
  model_params_signature <- reactive({
    p <- params()
    p$cost_summary_stat <- NULL
    p$slaughter_summary_stat <- NULL
    p
  })

  invalidate_previous_results <- function(reason) {
    if (!is.null(sim_results())) {
      sim_results(NULL)
      optimization_results(NULL)
      optimization_repetitions(NULL)
      optimization_status("The current scenario has changed; run it again before a new strategy evaluation.")
      run_status_text(paste0(reason, " Run the simulation again to obtain results consistent with the current settings."))
    }
  }

  last_model_params_signature <- reactiveVal(NULL)
  observeEvent(model_params_signature(), {
    current_signature <- model_params_signature()
    previous_signature <- last_model_params_signature()
    if (!is.null(previous_signature) && !identical(current_signature, previous_signature)) {
      invalidate_previous_results("A model parameter was changed.")
    }
    last_model_params_signature(current_signature)
  }, ignoreInit = FALSE)

  observeEvent(
    list(input$tub_file, input$slaughter_file, input$extension_file, input$movements_file, input$dairy_herds_file),
    {
      invalidate_previous_results("An input file was changed.")
    },
    ignoreInit = TRUE
  )

  observeEvent(
    list(input$inventory_herd_col, input$inventory_birth_col, input$inventory_animal_col, input$inventory_category_col),
    {
      invalidate_previous_results("The inventory column mapping was changed.")
    },
    ignoreInit = TRUE
  )

  observeEvent(
    list(
      input$movement_source_col, input$movement_destination_col,
      input$movement_year_col, input$movement_n_col,
      input$exclusion_herd_col, input$dairy_herd_col,
      input$slaughter_herd_col, input$slaughter_year_col, input$slaughter_total_col
    ),
    {
      invalidate_previous_results("An input-file column mapping was changed.")
    },
    ignoreInit = TRUE
  )

  observeEvent(input$tub_file, {
    showNotification(paste("Inventory loaded:", input$tub_file$name), type = "message", duration = 5)
  }, ignoreInit = TRUE)

  observeEvent(input$slaughter_file, {
    showNotification(paste("Slaughterhouse file loaded:", input$slaughter_file$name), type = "message", duration = 5)
  }, ignoreInit = TRUE)
  
  observeEvent(input$extension_file, {
    showNotification(paste("Exclusion file loaded:", input$extension_file$name), type = "message", duration = 5)
  }, ignoreInit = TRUE)
  
  observeEvent(input$dairy_herds_file, {
    showNotification(paste("Dairy-herd file loaded:", input$dairy_herds_file$name), type = "message", duration = 5)
  }, ignoreInit = TRUE)

  observeEvent(input$movements_file, {
    showNotification(paste("Movement file loaded:", input$movements_file$name), type = "message", duration = 5)
  }, ignoreInit = TRUE)
  
  output$run_status <- renderText({ run_status_text() })

  output$inventory_mapping_ui <- renderUI({
    if (is.null(input$tub_file)) return(NULL)

    header <- tryCatch(
      names(data.table::fread(
        input$tub_file$datapath,
        nrows = 0,
        check.names = FALSE,
        showProgress = FALSE
      )),
      error = function(e) character(0)
    )

    if (length(header) == 0L) {
      return(tags$div(class = "status-panel status-error", "Unable to read inventory headers."))
    }

    choices_required <- c("— select a column —" = "", stats::setNames(header, header))
    choices_optional <- c("— none / not available —" = "", stats::setNames(header, header))

    tags$div(
      class = "status-panel status-ok",
      style = "margin-top:10px;",
      tags$strong("Map file columns to model variables"),
      tags$p("Original column names remain unchanged in your file; the model then uses generic internal names."),
      fluidRow(
        column(
          3,
          selectInput(
            "inventory_herd_col",
            "herd_id — herd identifier (required)",
            choices = choices_required,
            selected = guess_inventory_column(header, "herd")
          )
        ),
        column(
          3,
          selectInput(
            "inventory_birth_col",
            "birth_date — date of birth (required)",
            choices = choices_required,
            selected = guess_inventory_column(header, "birth")
          )
        ),
        column(
          3,
          selectInput(
            "inventory_animal_col",
            "animal_id — individual identifier (optional)",
            choices = choices_optional,
            selected = guess_inventory_column(header, "animal")
          )
        ),
        column(
          3,
          selectInput(
            "inventory_category_col",
            "herd category (optional; bulk milk)",
            choices = choices_optional,
            selected = guess_inventory_column(header, "category")
          )
        )
      )
    )
  })
  
  output$dairy_herds_mapping_ui <- renderUI({
    if (is.null(input$dairy_herds_file)) return(NULL)
    header <- tryCatch(
      read_generic_header(input$dairy_herds_file$datapath, input$dairy_herds_file$name),
      error = function(e) character(0)
    )
    if (length(header) == 0L) {
      return(tags$div(class = "status-panel status-error", "Unable to read dairy-herd file headers."))
    }
    choices <- c("— select a column —" = "", stats::setNames(header, header))
    tags$div(
      class = "status-panel status-ok", style = "margin-top:10px;",
      tags$strong("Map the dairy-herd file column"),
      selectInput(
        "dairy_herd_col", "herd_id — dairy-herd identifier",
        choices = choices, selected = guess_exclusion_column(header)
      )
    )
  })

  output$dairy_category_value_ui <- renderUI({
    if (!bulk_milk_enabled_input() ||
        !identical(input$dairy_identification_source %||% "inventory_category", "inventory_category")) {
      return(NULL)
    }
    if (is.null(input$tub_file) || !nzchar(input$inventory_category_col %||% "")) {
      return(tags$div(class = "status-panel status-warn", "First select a category column in the inventory."))
    }
    vals <- tryCatch({
      x <- data.table::fread(
        input$tub_file$datapath,
        select = input$inventory_category_col,
        colClasses = list(character = input$inventory_category_col),
        keepLeadingZeros = TRUE, check.names = FALSE, showProgress = FALSE
      )[[1L]]
      sort(unique(stringr::str_squish(as.character(x[!is.na(x) & as.character(x) != ""]))))
    }, error = function(e) character(0))
    if (length(vals) == 0L) {
      return(tags$div(class = "status-panel status-error", "No usable category value was found in the selected column."))
    }
    normalized <- normalize_category_value(vals)
    preferred <- which(normalized %in% c("dairy", "dairy", "laitiere", "dairy", "dairy herd", "milk"))
    selected <- if (length(preferred) > 0L) vals[preferred[1L]] else vals[1L]
    selectInput(
      "dairy_category_value",
      "Value identifying a dairy herd",
      choices = stats::setNames(vals, vals), selected = selected
    )
  })

  # Cet output est défini plus bas que la boucle générale outputOptions().
  # Shiny exige que l'output existe avant outputOptions(); on configure donc
  # suspendWhenHidden ici, immédiatement après sa définition.
  outputOptions(output, "dairy_category_value_ui", suspendWhenHidden = FALSE)

  output$movement_mapping_ui <- renderUI({
    if (is.null(input$movements_file)) return(NULL)

    header <- tryCatch(
      names(data.table::fread(
        input$movements_file$datapath,
        nrows = 0,
        check.names = FALSE,
        showProgress = FALSE
      )),
      error = function(e) character(0)
    )

    if (length(header) == 0L) {
      return(tags$div(class = "status-panel status-error", "Unable to read movement-file headers."))
    }

    choices <- c("— select a column —" = "", stats::setNames(header, header))

    tags$div(
      class = "status-panel status-ok",
      style = "margin-top:10px;",
      tags$strong("Map movement-file columns"),
      fluidRow(
        column(
          3,
          selectInput(
            "movement_source_col",
            "source_herd_id — source herd",
            choices = choices,
            selected = guess_movement_column(header, "source")
          )
        ),
        column(
          3,
          selectInput(
            "movement_destination_col",
            "destination_herd_id — destination herd",
            choices = choices,
            selected = guess_movement_column(header, "destination")
          )
        ),
        column(
          3,
          selectInput(
            "movement_year_col",
            "year — movement year",
            choices = choices,
            selected = guess_movement_column(header, "year")
          )
        ),
        column(
          3,
          selectInput(
            "movement_n_col",
            "n_animals — number of cattle",
            choices = choices,
            selected = guess_movement_column(header, "n_animals")
          )
        )
      )
    )
  })

  output$exclusion_mapping_ui <- renderUI({
    if (is.null(input$extension_file)) return(NULL)

    header <- tryCatch(
      names(readxl::read_excel(
        input$extension_file$datapath,
        sheet = 1,
        n_max = 0,
        .name_repair = "minimal"
      )),
      error = function(e) character(0)
    )

    if (length(header) == 0L) {
      return(tags$div(class = "status-panel status-error", "Unable to read herd-exclusion file headers."))
    }

    choices <- c("— select a column —" = "", stats::setNames(header, header))
    tags$div(
      class = "status-panel status-ok",
      style = "margin-top:10px;",
      tags$strong("Map exclusion-file column"),
      selectInput(
        "exclusion_herd_col",
        "herd_id — herd identifier",
        choices = choices,
        selected = guess_exclusion_column(header)
      )
    )
  })

  output$slaughter_perf_mode_summary_ui <- renderUI({
    se_mode <- input$slaughter_se_age_mode %||% "global"
    sp_mode <- input$slaughter_sp_age_mode %||% "global"
    use_age <- identical(se_mode, "age") || identical(sp_mode, "age")

    if (use_age) {
      tags$div(
        class = "status-panel status-warn",
        tags$strong("Slaughterhouse surveillance stratified into four age groups."),
        tags$br(),
        paste0(
          "Se : ", if (identical(se_mode, "age")) "age-dependent" else "global",
          " ; Sp : ", if (identical(sp_mode, "age")) "age-dependent" else "global",
          ". The file provides examined counts for <1, 1–<2, 2–<5 and ≥5 years."
        )
      )
    } else {
      tags$div(
        class = "status-panel status-ok",
        tags$strong("Global Se and Sp."),
        tags$br(),
        "The slaughterhouse file uses herd_id + Year + n_examined. Multiple historical years may be provided. n_examined is the historical requested surveillance count; the simulated count actually used is capped by the current simulated herd population."
      )
    }
  })

  output$slaughter_format_guide_ui <- renderUI({
    use_age <- identical(input$slaughter_se_age_mode %||% "global", "age") ||
      identical(input$slaughter_sp_age_mode %||% "global", "age")

    if (!use_age) {
      return(tagList(
        tags$div(
          class = "status-panel status-ok",
          tags$strong("Global Se and Sp."),
          tags$br(),
          "The file must contain herd_id + Year + n_examined. Each row describes one herd for one historical year. The raw annual count is retained for audit, while the count used by surveillance is capped by the current simulated herd population."
        ),
        tags$strong("Expected format:"),
        tags$table(
          class = "table table-bordered table-condensed",
          style = "margin-top:8px; margin-bottom:8px; background:#fff; max-width:560px;",
          tags$thead(tags$tr(tags$th("herd_id"), tags$th("Year"), tags$th("n_examined"))),
          tags$tbody(
            tags$tr(tags$td("H001"), tags$td("2022"), tags$td("12")),
            tags$tr(tags$td("H001"), tags$td("2023"), tags$td("9")),
            tags$tr(tags$td("H002"), tags$td("2023"), tags$td("8"))
          )
        )
      ))
    }

    tagList(
      tags$div(
        class = "status-panel status-warn",
        tags$strong("At least one diagnostic performance measure is age-dependent."),
        tags$br(),
        "The file must provide Year and four examined counts. Multiple historical years may be provided for each herd. No detailed monthly age classes are required."
      ),
      tags$strong("Expected format:"),
      tags$table(
        class = "table table-bordered table-condensed",
        style = "margin-top:8px; margin-bottom:8px; background:#fff;",
        tags$thead(tags$tr(
          tags$th("herd_id"),
          tags$th("Year"),
          tags$th("n_examined_lt1"),
          tags$th("n_examined_1_2"),
          tags$th("n_examined_2_5"),
          tags$th("n_examined_5plus"),
          tags$th("total_examined (optional)")
        )),
        tags$tbody(tags$tr(
          tags$td("H001"), tags$td("2023"), tags$td("2"), tags$td("4"), tags$td("10"), tags$td("5"), tags$td("21")
        ))
      ),
      tags$div(
        class = "plain-help",
        "Each count must be an integer ≥ 0. total_examined is optional; if present, it must exactly equal the sum of the four age groups."
      )
    )
  })

  output$download_slaughter_template <- downloadHandler(
    filename = function() {
      use_age <- identical(input$slaughter_se_age_mode %||% "global", "age") ||
        identical(input$slaughter_sp_age_mode %||% "global", "age")
      if (use_age) "slaughterhouse_template_4_age_groups.xlsx" else "slaughterhouse_template_global.xlsx"
    },
    content = function(file) {
      use_age <- identical(input$slaughter_se_age_mode %||% "global", "age") ||
        identical(input$slaughter_sp_age_mode %||% "global", "age")

      wb <- openxlsx::createWorkbook()
      openxlsx::addWorksheet(wb, "Slaughterhouse")
      openxlsx::addWorksheet(wb, "Instructions")

      if (use_age) {
        template <- data.frame(
          herd_id = character(0),
          Year = integer(0),
          n_examined_lt1 = integer(0),
          n_examined_1_2 = integer(0),
          n_examined_2_5 = integer(0),
          n_examined_5plus = integer(0),
          check.names = FALSE
        )
        instructions <- data.frame(
          Item = c(
            "One row", "herd_id", "Year", "n_examined_lt1", "n_examined_1_2",
            "n_examined_2_5", "n_examined_5plus", "total_examined"
          ),
          Rule = c(
            "One herd × historical-year record. Multiple years may be provided for the same herd.",
            "Herd identifier, identical to the inventory.",
            "Historical slaughterhouse-surveillance year; positive integer.",
            "Number of examined cattle younger than 1 year.",
            "Number of examined cattle aged 1 to <2 years.",
            "Number of examined cattle aged 2 to <5 years.",
            "Number of examined cattle aged 5 years or older.",
            "Optional column. If included, it must equal the sum of the four age groups."
          ),
          check.names = FALSE
        )
      } else {
        template <- data.frame(
          herd_id = character(0),
          Year = integer(0),
          n_examined = integer(0),
          check.names = FALSE
        )
        instructions <- data.frame(
          Item = c("One row", "herd_id", "Year", "n_examined"),
          Rule = c(
            "One herd × historical-year record. Multiple years may be provided for the same herd.",
            "Herd identifier, identical to the inventory.",
            "Historical slaughterhouse-surveillance year; positive integer.",
            "Annual number of cattle examined at slaughter; integer >= 0."
          ),
          check.names = FALSE
        )
      }

      bovine_write_data(wb, "Slaughterhouse", template, colNames = TRUE)
      herd_id_text_style <- openxlsx::createStyle(numFmt = "@")
      openxlsx::addStyle(
        wb, "Slaughterhouse", herd_id_text_style,
        rows = 2:50001, cols = 1, gridExpand = TRUE, stack = TRUE
      )
      bovine_write_data(wb, "Instructions", instructions, colNames = TRUE)
      openxlsx::freezePane(wb, "Slaughterhouse", firstRow = TRUE)
      openxlsx::freezePane(wb, "Instructions", firstRow = TRUE)
      openxlsx::setColWidths(wb, "Slaughterhouse", cols = seq_len(ncol(template)), widths = "auto")
      openxlsx::setColWidths(wb, "Instructions", cols = 1:2, widths = c(24, 90))
      openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
    }
  )

  output$slaughter_mapping_ui <- renderUI({
    if (is.null(input$slaughter_file)) return(NULL)

    header <- tryCatch(
      read_generic_header(
        input$slaughter_file$datapath,
        input$slaughter_file$name
      ),
      error = function(e) character(0)
    )

    if (length(header) == 0L) {
      return(tags$div(class = "status-panel status-error", "Unable to read slaughterhouse-file headers."))
    }

    use_age <- identical(input$slaughter_se_age_mode %||% "global", "age") ||
      identical(input$slaughter_sp_age_mode %||% "global", "age")
    choices_required <- c("— select a column —" = "", stats::setNames(header, header))
    choices_optional <- c("— none / not available —" = "", stats::setNames(header, header))

    missing_age_message <- NULL
    if (use_age) {
      required_age_cols <- unname(SLAUGHTER_INPUT_AGE_COLS)
      missing_age <- setdiff(required_age_cols, header)
      if (length(missing_age) > 0L) {
        missing_age_message <- tags$div(
          class = "status-panel status-warn",
          style = "margin-top:8px;",
          paste0(
            "Missing required columns: ",
            paste(missing_age, collapse = ", "),
            ". Preferably use the provided Excel template."
          )
        )
      }
    }

    tags$div(
      class = "status-panel status-ok",
      style = "margin-top:10px;",
      tags$strong("Map slaughterhouse-file columns"),
      fluidRow(
        column(
          4,
          selectInput(
            "slaughter_herd_col",
            "herd_id — herd identifier",
            choices = choices_required,
            selected = guess_slaughter_column(header, "herd")
          )
        ),
        column(
          4,
          selectInput(
            "slaughter_year_col",
            "Year — historical year",
            choices = choices_required,
            selected = guess_slaughter_column(header, "year")
          )
        ),
        column(
          4,
          selectInput(
            "slaughter_total_col",
            if (use_age) "total_examined — optional consistency check" else "n_examined — annual number examined",
            choices = if (use_age) choices_optional else choices_required,
            selected = guess_slaughter_column(header, "total")
          )
        )
      ),
      missing_age_message
    )
  })

  inventory_mapping_ok <- reactive({
    if (is.null(input$tub_file)) return(FALSE)
    required <- c(input$inventory_herd_col %||% "", input$inventory_birth_col %||% "")
    optional_animal <- input$inventory_animal_col %||% ""
    optional_category <- input$inventory_category_col %||% ""
    mapped <- c(required, optional_animal, optional_category)
    mapped <- mapped[nzchar(mapped)]
    all(nzchar(required)) && anyDuplicated(mapped) == 0L
  })

  dairy_mapping_ok <- reactive({
    if (!bulk_milk_enabled_input()) return(TRUE)
    source <- input$dairy_identification_source %||% "inventory_category"
    if (identical(source, "inventory_category")) {
      return(
        nzchar(input$inventory_category_col %||% "") &&
          nzchar(input$dairy_category_value %||% "")
      )
    }
    if (identical(source, "separate_file")) {
      return(!is.null(input$dairy_herds_file) && nzchar(input$dairy_herd_col %||% ""))
    }
    FALSE
  })

  movements_enabled_input <- reactive({
    if (identical(as.character(input$app_mode %||% ""), "guided")) {
      return(isTRUE(input$guided_use_movements))
    }
    TRUE
  })

  movement_mapping_ok <- reactive({
    if (!isTRUE(movements_enabled_input())) return(TRUE)
    if (is.null(input$movements_file)) return(FALSE)
    selected <- c(
      input$movement_source_col %||% "",
      input$movement_destination_col %||% "",
      input$movement_year_col %||% "",
      input$movement_n_col %||% ""
    )
    all(nzchar(selected)) && anyDuplicated(selected) == 0L
  })

  exclusion_mapping_ok <- reactive({
    if (is.null(input$extension_file)) return(TRUE)
    nzchar(input$exclusion_herd_col %||% "")
  })

  slaughter_mapping_ok <- reactive({
    if (!isTRUE(input$consider_slaughter)) return(TRUE)
    if (is.null(input$slaughter_file)) return(FALSE)

    herd_col <- input$slaughter_herd_col %||% ""
    year_col <- input$slaughter_year_col %||% ""
    total_col <- input$slaughter_total_col %||% ""
    if (!nzchar(herd_col) || !nzchar(year_col) || identical(herd_col, year_col)) return(FALSE)

    se_mode <- input$slaughter_se_age_mode %||% "global"
    sp_mode <- input$slaughter_sp_age_mode %||% "global"
    if (!(se_mode %in% c("global", "age")) || !(sp_mode %in% c("global", "age"))) return(FALSE)
    use_age <- identical(se_mode, "age") || identical(sp_mode, "age")

    if (!use_age) {
      return(nzchar(total_col) && !(total_col %in% c(herd_col, year_col)))
    }

    header <- tryCatch(
      read_generic_header(
        input$slaughter_file$datapath,
        input$slaughter_file$name
      ),
      error = function(e) character(0)
    )
    required_age_cols <- unname(SLAUGHTER_INPUT_AGE_COLS)
    !(herd_col %in% required_age_cols) &&
      !(year_col %in% required_age_cols) &&
      all(required_age_cols %in% header) &&
      (!nzchar(total_col) || !(total_col %in% c(herd_col, year_col, required_age_cols)))
  })

  output$file_status <- renderUI({
    file_line <- function(label, file, optional = FALSE) {
      if (is.null(file)) {
        tags$p(
          tags$strong(label),
          if (optional) " not loaded — optional" else " not loaded",
          style = if (optional) "color:#666;" else "color:#b00020;"
        )
      } else {
        tags$p(
          tags$strong(label),
          paste0(" loaded: ", file$name, " - ", round(file$size / 1024^2, 2), " MB"),
          style = "color:#006400;"
        )
      }
    }
    tagList(
      file_line("Individual inventory:", input$tub_file),
      if (identical(as.character(input$app_mode %||% ""), "advanced"))
        file_line("Slaughterhouse file:", input$slaughter_file, optional = !isTRUE(input$consider_slaughter)) else NULL,
      file_line("Herds to exclude:", input$extension_file, optional = TRUE),
      if (bulk_milk_enabled_input() &&
          identical(input$dairy_identification_source %||% "inventory_category", "separate_file")) {
        file_line("Dairy herds:", input$dairy_herds_file, optional = FALSE)
      } else if (identical(as.character(input$app_mode %||% ""), "advanced")) {
        file_line("Dairy herds:", input$dairy_herds_file, optional = TRUE)
      } else NULL,
      if (isTRUE(movements_enabled_input())) {
        file_line("Movement file:", input$movements_file)
      } else if (identical(as.character(input$app_mode %||% ""), "guided")) {
        tags$p(tags$strong("Between-herd movements:"), " not simulated", style = "color:#666;")
      } else NULL,
      if (!is.null(input$tub_file) && (!isTRUE(movements_enabled_input()) || !is.null(input$movements_file)) &&
          (!bulk_milk_enabled_input() ||
             !identical(input$dairy_identification_source %||% "inventory_category", "separate_file") ||
             !is.null(input$dairy_herds_file)) &&
          (!isTRUE(input$consider_slaughter) || !is.null(input$slaughter_file)) &&
          inventory_mapping_ok() && movement_mapping_ok() && exclusion_mapping_ok() && dairy_mapping_ok() && slaughter_mapping_ok()) {
        tags$p(tags$strong("Ready to run the simulation."), style = "color:#006400;")
      } else if ((!is.null(input$tub_file) && !inventory_mapping_ok()) ||
                 (isTRUE(movements_enabled_input()) && !is.null(input$movements_file) && !movement_mapping_ok()) ||
                 (!is.null(input$extension_file) && !exclusion_mapping_ok()) ||
                 (!is.null(input$dairy_herds_file) && !dairy_mapping_ok()) ||
                 (isTRUE(input$consider_slaughter) && !is.null(input$slaughter_file) && !slaughter_mapping_ok())) {
        tags$p("One or more files are loaded, but their column mappings are incomplete or invalid.", style = "color:#b36b00;")
      } else {
        tags$p(
          if (identical(as.character(input$app_mode %||% ""), "guided")) {
            "Load the individual inventory. If between-herd movements are enabled, load the movement file. If bulk-milk surveillance uses a separate dairy-herd file, load that file as well."
          } else {
            "Load at least the individual inventory and movement file; add the dairy-herd file when that source is selected for bulk milk, and the slaughterhouse file when slaughterhouse surveillance is enabled."
          },
          style = "color:#b00020;"
        )
      }
    )
  })

  output$rotation_explanation_ui <- renderUI({
    g <- suppressWarnings(as.integer(input$group_divisor %||% 5L))
    if (!is.finite(g) || g < 1L) return(NULL)
    combined <- bulk_milk_enabled_input() &&
      identical(bulk_milk_program_mode_input(), "combined")
    coverage <- format(round(100 / g, 1), decimal.mark = ".", trim = TRUE)
    herd_scope <- if (combined) "eligible non-dairy herds" else "eligible herds"
    tags$div(
      class = "rotation-inline-help",
      paste0("One group is scheduled each year (about ", coverage,
             "% of ", herd_scope, "). Rotation repeats every ",
             g, if (g == 1L) " year." else " years.")
    )
  })

  output$scenario_summary_ui <- renderUI({
    pathway <- input$diagnostic_pathway %||% "individual"
    sampling <- switch(
      input$test1_sampling_mode %||% "fixed",
      all = "all eligible cattle",
      percent = paste0(input$test1_sample_percent %||% 20, "% of eligible cattle"),
      fixed = paste0(input$test1_sample_n %||% 20, " cattle maximum"),
      "sampling not defined"
    )
    classic_active <- !(bulk_milk_enabled_input() &&
      identical(bulk_milk_program_mode_input(), "bulk_only"))
    classic_text <- if (!classic_active) {
      "disabled — bulk-milk-only scenario"
    } else if (identical(pathway, "sample_pool")) {
      paste0(
        "sample pools — ", sampling, "; maximum size ",
        input$sample_pool_size %||% 5,
        " cattle/pool; only cattle from positive pools receive individual Test 2"
      )
    } else {
      strategy <- if (identical(input$test_strategy %||% "series", "parallel")) {
        "individual tests in parallel"
      } else {
        "individual tests in series"
      }
      paste0(strategy, " — ", sampling)
    }

    risk_text <- if (!isTRUE(input$enable_risk_filter)) {
      "disabled"
    } else {
      active <- character(0)
      if (isTRUE(input$risk_use_herd_size)) active <- c(active, "herd size")
      if (isTRUE(input$risk_use_animals_received)) active <- c(active, "cattle received")
      if (isTRUE(input$risk_use_inbound_movements)) active <- c(active, "incoming movement records")
      if (isTRUE(input$risk_use_supplier_herds)) active <- c(active, "supplier herds")
      paste0(
        "enabled (", if (identical(input$risk_logic %||% "and", "and")) "AND" else "OR",
        ") : ", paste(active, collapse = ", ")
      )
    }

    bulk_text <- if (!bulk_milk_enabled_input()) {
      "disabled"
    } else {
      source_txt <- if (identical(input$dairy_identification_source %||% "inventory_category", "separate_file")) {
        "identified using a separate file"
      } else {
        paste0("category “", input$dairy_category_value %||% "-", "” from the inventory")
      }
      follow_txt <- switch(
        input$bulk_followup_sampling_mode %||% "all",
        all = "all eligible cattle",
        percent = paste0(input$bulk_followup_sample_percent %||% 100, "% of eligible cattle"),
        fixed = paste0(input$bulk_followup_sample_n %||% 20, " cattle maximum"),
        "follow-up not defined"
      )
      paste0(
        "enabled — mode ",
        if (identical(bulk_milk_program_mode_input(), "bulk_only")) "bulk milk only" else "combined: bulk milk in dairy herds + conventional testing in non-dairy herds",
        "; ", input$bulk_milk_annual_percent %||% 20,
        "% of dairy herds per year (target), ", source_txt,
        "; positive bulk-milk result → individual Test 2 in ", follow_txt
      )
    }

    tags$div(
      class = "scenario-summary",
      h4("Your scenario at a glance"),
      tags$ul(
        tags$li(tags$strong("Interface mode: "), if (identical(input$app_mode %||% "", "guided")) "Simplified — fixed scientific parameter values." else "Advanced scientific."),
        tags$li(tags$strong("Inventory reference date: "), as.character(input$inventory_reference_date %||% "not specified"), "."),
        tags$li(tags$strong("Confirmation assumption: "), "perfect confirmation of a final true-positive reactor; confirmation tests are not separately simulated."),
        tags$li(tags$strong("Horizon: "), paste0(input$n_years %||% "-", " simulated year(s).")),
        tags$li(tags$strong("Monte Carlo repetitions: "), paste0(input$n_rep %||% "-", " repetition(s).")),
        tags$li(tags$strong("Conventional testing: "), classic_text, "."),
        tags$li(tags$strong("Conventional-testing rotation: "), if (classic_active) paste0("1 group out of ", input$group_divisor %||% "-", " scheduled each year.") else "not used in this scenario."),
        if (identical(as.character(input$app_mode %||% ""), "advanced")) tags$li(tags$strong("Cross-cutting risk filter: "), risk_text, "."),
        if (identical(as.character(input$app_mode %||% ""), "guided")) {
          tags$li(tags$strong("Between-herd movements: "), if (isTRUE(input$guided_use_movements)) "included using the uploaded historical movement file." else "not simulated; herds evolve without movement-mediated infection spread.")
        },
        tags$li(tags$strong("Bulk-milk surveillance: "), bulk_text, "."),
        if (bulk_milk_enabled_input()) {
          tags$li(
            tags$strong("How the programmes are combined: "),
            if (identical(bulk_milk_program_mode_input(), "bulk_only")) {
              "no conventional serum testing."
            } else {
              "dairy herds use only the bulk-milk programme; screening serology is restricted to non-dairy herds."
            }
          )
        },
        tags$li(tags$strong("Individual sampling/follow-up ages: "),
          if (isTRUE(input$test_age_no_max %||% TRUE)) paste0("from ", input$test_age_min_days %||% "-", " day(s), no upper age limit.")
          else paste0("from ", input$test_age_min_days %||% "-", " day(s) to ", input$test_age_max_years %||% "-", " year(s).")),
        if (identical(as.character(input$app_mode %||% ""), "advanced")) tags$li(
          tags$strong("Repopulation: "),
          if (isTRUE(input$enable_repopulation)) paste0("enabled after ", input$repopulation_delay_years %||% 1, " year(s).") else "disabled."
        ),
        if (identical(as.character(input$app_mode %||% ""), "advanced") && isTRUE(input$exclude_belgian_fattening_0151)) tags$li(tags$strong("Belgium option: "), "herds with suffix -0151 excluded."),
        if (identical(as.character(input$app_mode %||% ""), "advanced")) {
          tags$li(tags$strong("Slaughterhouse: "), if (isTRUE(input$consider_slaughter)) "surveillance included." else "surveillance not included.")
        },
        tags$li(
          tags$strong("Field costs: "),
          paste0(input$cost_vet_transport %||% 0, " per veterinary visit; ", input$cost_sample_collection %||% 0, " per sampled animal.")
        ),
        tags$li(tags$strong("Cost currency: "), resolve_currency_code(input$currency_choice %||% "EUR"), ".")
      )
    )
  })

  output$readiness_ui <- renderUI({
    missing <- character(0)
    if (is.null(input$tub_file)) missing <- c(missing, "individual inventory")
    if (isTRUE(movements_enabled_input()) && is.null(input$movements_file)) missing <- c(missing, "movement file")
    if (bulk_milk_enabled_input() &&
        identical(input$dairy_identification_source %||% "inventory_category", "separate_file") &&
        is.null(input$dairy_herds_file)) {
      missing <- c(missing, "dairy-herd file")
    }
    if (isTRUE(input$consider_slaughter) && is.null(input$slaughter_file)) {
      missing <- c(missing, "slaughterhouse file")
    }

    mappings_ok <- inventory_mapping_ok() && movement_mapping_ok() &&
      exclusion_mapping_ok() && dairy_mapping_ok() && slaughter_mapping_ok()

    guided_error <- guided_validation_error()
    date_ok <- length(input$inventory_reference_date) == 1L &&
      !is.na(as.Date(input$inventory_reference_date))

    if (length(missing) == 0L && mappings_ok && !date_ok) {
      tags$div(class = "status-panel status-warn",
        tags$strong("Inventory reference date is missing or invalid."), tags$br(),
        "Select a valid reference date in 1. Data. It must correspond to the uploaded inventory snapshot."
      )
    } else if (length(missing) == 0L && mappings_ok && isTRUE(model_controls_ready())) {
      NULL
    } else if (length(missing) == 0L && mappings_ok && !is.null(guided_error)) {
      tags$div(
        class = "status-panel status-warn",
        tags$strong("Simplified-mode input required."),
        tags$br(),
        guided_error
      )
    } else if (length(missing) == 0L && mappings_ok && !isTRUE(model_controls_ready())) {
      tags$div(
        class = "status-panel status-warn",
        tags$strong("Scientific controls are being synchronised."),
        tags$br(),
        "Wait a moment before launching the simulation."
      )
    } else if (length(missing) == 0L && !mappings_ok) {
      tags$div(
        class = "status-panel status-warn",
        tags$strong("Incomplete column mapping."),
        tags$br(),
        "Check the column mappings under each loaded file in the Data tab."
      )
    } else {
      tags$div(
        class = "status-panel status-error",
        tags$strong("Still missing: "),
        paste(missing, collapse = ", "),
        ". Return to the “1. Data” tab."
      )
    }
  })

  observeEvent(input$run, {
    sim_results(NULL)
    optimization_results(NULL)
    optimization_repetitions(NULL)
    optimization_status("The current scenario is being recalculated.")
    if (length(input$inventory_reference_date) != 1L ||
        is.na(as.Date(input$inventory_reference_date))) {
      run_status_text("Inventory reference date is missing or invalid.")
      showModal(modalDialog(
        title = "Invalid inventory reference date",
        "Return to 1. Data and select a valid inventory reference date that matches the uploaded snapshot.",
        easyClose = TRUE
      ))
      return(NULL)
    }
    if (is.null(input$tub_file) ||
        (isTRUE(movements_enabled_input()) && is.null(input$movements_file)) ||
        (bulk_milk_enabled_input() &&
         identical(input$dairy_identification_source %||% "inventory_category", "separate_file") &&
         is.null(input$dairy_herds_file)) ||
        (isTRUE(input$consider_slaughter) && is.null(input$slaughter_file))) {
      run_status_text("Required files are missing.")
      showModal(modalDialog(
        title = "Missing files",
        if (identical(as.character(input$app_mode %||% ""), "guided")) {
          "Load the individual inventory. If between-herd movements are enabled, load the movement file. For bulk-milk surveillance using a separate dairy-herd file, load that file as well."
        } else {
          "Load the individual inventory and movement file. For bulk-milk surveillance using a separate dairy-herd file, load that file as well. If slaughterhouse surveillance is enabled, load the corresponding slaughterhouse file. The herd-exclusion file is optional."
        },
        easyClose = TRUE
      ))
      return(NULL)
    }

    if (!inventory_mapping_ok() || !movement_mapping_ok() ||
        !exclusion_mapping_ok() || !dairy_mapping_ok() || !slaughter_mapping_ok()) {
      run_status_text("Column mapping is incomplete or invalid.")
      showModal(modalDialog(
        title = "Column mapping requires attention",
        if (identical(as.character(input$app_mode %||% ""), "guided")) {
          "Check the inventory column mapping; if between-herd movements are enabled, check the movement mapping as well. Also check the optional herd-exclusion mapping if that file is used and the dairy-herd mapping when a separate dairy-herd file is used."
        } else {
          "Check the column mappings for the inventory, movements, exclusion file if used, dairy-herd identification for bulk-milk surveillance, and slaughterhouse file if enabled. Each required variable must be mapped to a distinct column when necessary."
        },
        easyClose = TRUE
      ))
      return(NULL)
    }

    guided_error <- guided_validation_error()
    if (!is.null(guided_error)) {
      run_status_text("Simplified-mode parameter input is incomplete.")
      showModal(modalDialog(
        title = "Simplified-mode input required",
        guided_error,
        easyClose = TRUE
      ))
      return(NULL)
    }

    if (!isTRUE(model_controls_ready())) {
      schedule_guided_sync()
      run_status_text("Scientific controls are still synchronising.")
      showModal(modalDialog(
        title = "Please wait a moment",
        "The scientific controls have not finished synchronising with the selected mode. Wait briefly and click Run simulation again.",
        easyClose = TRUE
      ))
      return(NULL)
    }
    
    validation_error <- NULL
    scalar_finite <- function(x) !is.null(x) && length(x) == 1L && is.finite(as.numeric(x))
    check_min_max <- function(min_val, max_val, msg) {
      if (is.null(min_val) && is.null(max_val)) return(NULL)
      if (!scalar_finite(min_val) || !scalar_finite(max_val)) return(paste0(msg, " Missing or non-numeric value."))
      if (as.numeric(min_val) > as.numeric(max_val)) msg else NULL
    }
    check_central <- function(dist, central_val, min_val, max_val, msg) {
      if (!dist %in% c("triangulaire", "betapert", "beta")) return(NULL)
      if (!scalar_finite(central_val) || !scalar_finite(min_val) || !scalar_finite(max_val)) {
        return(paste0(msg, " Missing or non-numeric value."))
      }
      central_num <- as.numeric(central_val)
      min_num <- as.numeric(min_val)
      max_num <- as.numeric(max_val)
      if (central_num < min_num || central_num > max_num) return(msg)
      if (identical(dist, "beta") && min_num < max_num &&
          (central_num <= min_num || central_num >= max_num)) {
        return(paste0(msg, " For a non-degenerate Beta distribution, the mean must lie strictly between min and max."))
      }
      NULL
    }
    check_kappa <- function(dist, kappa_val, msg) {
      if (!identical(dist, "beta")) return(NULL)
      if (!scalar_finite(kappa_val) || as.numeric(kappa_val) < 2) msg else NULL
    }
    check_positive_integer <- function(x, label) {
      if (!scalar_finite(x) || as.numeric(x) < 1 || as.numeric(x) != floor(as.numeric(x))) {
        paste0(label, " must be an integer >= 1.")
      } else NULL
    }
    check_unit_interval <- function(values, label) {
      values <- unlist(values, use.names = FALSE)
      if (length(values) == 0L || any(!is.finite(as.numeric(values))) ||
          any(as.numeric(values) < 0 | as.numeric(values) > 1)) {
        paste0(label, " must remain within [0, 1].")
      } else NULL
    }

    validation_error <- validation_error %||% check_positive_integer(input$n_rep, "Number of repetitions")
    validation_error <- validation_error %||% check_positive_integer(input$n_years, "Number of simulated years")
    if (is.null(validation_error) && !(surveillance_program_input() %in% c("serology_only", "bulk_only", "combined"))) {
      validation_error <- "Choose a valid surveillance programme."
    }
    classic_active_input <- classic_testing_enabled_input()
    if (is.null(validation_error) && classic_active_input) {
      validation_error <- check_positive_integer(input$group_divisor, "Number of rotation groups")
    }
    if (is.null(validation_error) && classic_active_input && !(input$diagnostic_pathway %||% "individual") %in% c("individual", "sample_pool")) {
      validation_error <- "The conventional-testing method must be individual or pooled."
    }
    if (is.null(validation_error) && classic_active_input && identical(input$diagnostic_pathway %||% "individual", "sample_pool")) {
      validation_error <- check_positive_integer(input$sample_pool_size, "Maximum number of cattle per pool")
    }
    if (is.null(validation_error) && isTRUE(input$enable_risk_filter)) {
      if (!(input$risk_logic %||% "and") %in% c("and", "or")) {
        validation_error <- "Risk criteria must be combined using AND or OR."
      }
      risk_flags <- c(
        isTRUE(input$risk_use_herd_size),
        isTRUE(input$risk_use_animals_received),
        isTRUE(input$risk_use_inbound_movements),
        isTRUE(input$risk_use_supplier_herds)
      )
      if (is.null(validation_error) && !any(risk_flags)) {
        validation_error <- "The risk filter is enabled but no criterion is selected."
      }
      if (is.null(validation_error) && isTRUE(input$risk_use_herd_size)) {
        if (!scalar_finite(input$risk_herd_size_min) || !scalar_finite(input$risk_herd_size_max) ||
            input$risk_herd_size_min < 0 || input$risk_herd_size_max < input$risk_herd_size_min) {
          validation_error <- "For herd-size risk, enter a minimum size >= 0 and a maximum size >= the minimum."
        }
      }
      if (is.null(validation_error) && isTRUE(input$risk_use_animals_received)) {
        val <- suppressWarnings(as.numeric(input$risk_animals_received_min))
        if (!is.finite(val) || val < 0 || val != floor(val)) {
          validation_error <- "Minimum cattle received must be an integer >= 0."
        }
      }
      if (is.null(validation_error) && isTRUE(input$risk_use_inbound_movements)) {
        val <- suppressWarnings(as.numeric(input$risk_inbound_movements_min))
        if (!is.finite(val) || val < 0 || val != floor(val)) {
          validation_error <- "Minimum incoming movement records must be an integer >= 0."
        }
      }
      if (is.null(validation_error) && isTRUE(input$risk_use_supplier_herds)) {
        val <- suppressWarnings(as.numeric(input$risk_supplier_herds_min))
        if (!is.finite(val) || val < 0 || val != floor(val)) {
          validation_error <- "Minimum supplier herds must be an integer >= 0."
        }
      }
    }

    if (is.null(validation_error) && bulk_milk_enabled_input()) {
      if (is.null(validation_error) && (!scalar_finite(input$bulk_milk_annual_percent) || input$bulk_milk_annual_percent <= 0 || input$bulk_milk_annual_percent > 100)) {
        validation_error <- "The annual proportion of dairy herds tested must be > 0 and <= 100%."
      }
      source_dairy <- input$dairy_identification_source %||% "inventory_category"
      if (!(source_dairy %in% c("inventory_category", "separate_file"))) {
        validation_error <- "Choose a valid source for identifying dairy herds."
      } else if (identical(source_dairy, "inventory_category")) {
        if (!nzchar(input$inventory_category_col %||% "")) {
          validation_error <- "For bulk-milk surveillance using inventory categories, map a herd-category column."
        } else if (!nzchar(as.character(input$dairy_category_value %||% ""))) {
          validation_error <- "Select the category value identifying dairy herds."
        }
      } else {
        if (is.null(input$dairy_herds_file) || !nzchar(input$dairy_herd_col %||% "")) {
          validation_error <- "For bulk-milk surveillance using a separate file, load the dairy-herd file and map its herd_id column."
        }
      }
      if (is.null(validation_error) && !(input$bulk_followup_sampling_mode %||% "all") %in% c("all", "percent", "fixed")) {
        validation_error <- "Invalid bulk-milk follow-up sampling mode."
      }
      if (is.null(validation_error) && identical(input$bulk_followup_sampling_mode, "percent") &&
          (!scalar_finite(input$bulk_followup_sample_percent) || input$bulk_followup_sample_percent < 0 || input$bulk_followup_sample_percent > 100)) {
        validation_error <- "The individual follow-up percentage after bulk milk must be between 0 and 100."
      }
      if (is.null(validation_error) && identical(input$bulk_followup_sampling_mode, "fixed") &&
          (!scalar_finite(input$bulk_followup_sample_n) || input$bulk_followup_sample_n < 1 || input$bulk_followup_sample_n != floor(input$bulk_followup_sample_n))) {
        validation_error <- "The fixed number of cattle in bulk-milk follow-up must be an integer >= 1."
      }
    }
    if (isTRUE(input$enable_repopulation)) {
      validation_error <- validation_error %||% check_positive_integer(input$repopulation_delay_years, "Repopulation delay")
      if (is.null(validation_error) && as.numeric(input$repopulation_delay_years) > 50) {
        validation_error <- "Repopulation delay must be <= 50 years."
      }
    }
    if (is.null(validation_error) && classic_active_input && identical(input$diagnostic_pathway %||% "individual", "individual") &&
        !(input$test_strategy %||% "series") %in% c("series", "parallel")) {
      validation_error <- "The individual diagnostic strategy must be 'series' or 'parallel'."
    }
    if (is.null(validation_error) && as.numeric(input$n_rep) > 10000) validation_error <- "Number of repetitions must be <= 10,000."
    if (is.null(validation_error) &&
        (!scalar_finite(input$rep_workers) || input$rep_workers < 1 ||
         input$rep_workers != floor(input$rep_workers) || input$rep_workers > BOVINE_REP_WORKERS_LIMIT)) {
      validation_error <- paste0("Parallel workers must be an integer between 1 and ", BOVINE_REP_WORKERS_LIMIT, ".")
    }
    if (is.null(validation_error) && as.numeric(input$n_rep) > 1000 && isTRUE(input$keep_detailed_selection_log)) {
      validation_error <- "The detailed herd × year selection log must be disabled above 1,000 repetitions to protect server memory."
    }
    if (is.null(validation_error) && as.numeric(input$n_rep) > 1000 && isTRUE(input$collect_timing_profile)) {
      validation_error <- "The detailed timing profile must be disabled above 1,000 repetitions. Profile a representative smaller run instead."
    }
    if (is.null(validation_error) && as.numeric(input$n_years) > 30) validation_error <- "Number of simulated years must be <= 30."
    if (is.null(validation_error) && as.numeric(input$group_divisor) > 15) validation_error <- "Number of rotation groups must be <= 15."
    if (is.null(validation_error)) {
      age_min_days <- suppressWarnings(as.numeric(input$test_age_min_days))
      age_max_years <- if (isTRUE(input$test_age_no_max %||% TRUE)) 100 else suppressWarnings(as.numeric(input$test_age_max_years))
      age_max_days <- if (isTRUE(input$test_age_no_max %||% TRUE)) .Machine$integer.max else 365.25 * age_max_years
      if (!is.finite(age_min_days) || age_min_days < 1 || age_min_days != round(age_min_days)) {
        validation_error <- "The minimum testing age must be an integer number of days >= 1."
      } else if (!is.finite(age_max_years) || age_max_years <= 0) {
        validation_error <- "The maximum testing age must be strictly positive."
      } else if (age_min_days > age_max_days) {
        validation_error <- "The minimum testing age must be <= the maximum testing age."
      }
    }
    validation_error <- validation_error %||% check_positive_integer(input$master_seed, "Random seed")
    if (is.null(validation_error) && as.numeric(input$master_seed) > 2000000000) validation_error <- "Random seed must be <= 2,000,000,000."

    validation_error <- validation_error %||% check_min_max(input$herd_prev_min, input$herd_prev_max, "Minimum herd prevalence must be <= maximum.")
    validation_error <- validation_error %||% check_central(input$herd_prev_dist, input$herd_prev_central, input$herd_prev_min, input$herd_prev_max, "Central herd prevalence must lie between minimum and maximum.")
    validation_error <- validation_error %||% check_kappa(input$herd_prev_dist, input$herd_prev_kappa, "Beta concentration for herd prevalence must be >= 2.")
    validation_error <- validation_error %||% check_unit_interval(c(input$herd_prev_min, input$herd_prev_max, if (input$herd_prev_dist %in% c("triangulaire", "betapert", "beta", "fixe")) input$herd_prev_central else NULL), "Herd-prevalence parameters")

    validation_error <- validation_error %||% check_min_max(input$min_within, input$max_within, "Minimum within-herd prevalence must be <= maximum.")
    validation_error <- validation_error %||% check_central(input$within_prev_dist, input$within_prev_central, input$min_within, input$max_within, "Central within-herd prevalence must lie between minimum and maximum.")
    validation_error <- validation_error %||% check_kappa(input$within_prev_dist, input$within_prev_kappa, "Beta concentration for within-herd prevalence must be >= 2.")
    validation_error <- validation_error %||% check_unit_interval(c(input$min_within, input$max_within, if (input$within_prev_dist %in% c("triangulaire", "betapert", "beta", "fixe")) input$within_prev_central else NULL), "Within-herd prevalence parameters")

    if (is.null(validation_error)) {
      within_required <- if (identical(input$within_prev_dist, "fixe")) {
        input$within_prev_central
      } else {
        c(
          input$min_within,
          input$max_within,
          if (input$within_prev_dist %in% c("triangulaire", "betapert", "beta")) input$within_prev_central else NULL
        )
      }
      within_required <- suppressWarnings(as.numeric(unlist(within_required, use.names = FALSE)))
      if (length(within_required) == 0L || any(!is.finite(within_required)) || any(within_required <= 0)) {
        validation_error <- "Within-herd prevalence must be strictly greater than 0 because an infected herd cannot have zero within-herd prevalence."
      }
    }

    validation_error <- validation_error %||% check_min_max(input$wh_growth_min, input$wh_growth_max, "Minimum annual progression must be <= maximum.")
    validation_error <- validation_error %||% check_central(input$wh_growth_dist, input$wh_growth_central, input$wh_growth_min, input$wh_growth_max, "Central annual progression must lie between min and max.")
    validation_error <- validation_error %||% check_kappa(input$wh_growth_dist, input$wh_growth_kappa, "Beta concentration for annual progression must be >= 2.")
    validation_error <- validation_error %||% check_unit_interval(
      c(input$wh_growth_min, input$wh_growth_max,
        if (input$wh_growth_dist %in% c("triangulaire", "betapert", "beta", "fixe")) input$wh_growth_central else NULL),
      "Within-herd annual-progression parameters"
    )

    if (isTRUE(input$consider_slaughter)) {
      se_by_age_input <- identical(input$slaughter_se_age_mode %||% "global", "age")
      sp_by_age_input <- identical(input$slaughter_sp_age_mode %||% "global", "age")

      if (se_by_age_input) {
        for (key in SLAUGHTER_AGE_KEYS) {
          label <- SLAUGHTER_AGE_LABELS[[key]]
          se_min <- input[[paste0("slaughter_se_", key, "_min")]]
          se_central <- input[[paste0("slaughter_se_", key, "_central")]]
          se_max <- input[[paste0("slaughter_se_", key, "_max")]]
          se_kappa <- input[[paste0("slaughter_se_", key, "_kappa")]]

          se_required <- c(se_min, se_max)
          if (input$slaughter_sens_dist %in% c("triangulaire", "betapert", "beta", "fixe")) {
            se_required <- c(se_required, se_central)
          }
          if (length(se_required) == 0L || any(!is.finite(se_required)) ||
              any(se_required < 0 | se_required > 1)) {
            validation_error <- validation_error %||%
              paste0("Invalid slaughterhouse-sensitivity parameters for ", label, ".")
          }
          validation_error <- validation_error %||%
            check_min_max(se_min, se_max, paste0("Slaughterhouse sensitivity: min <= max for ", label, "."))
          validation_error <- validation_error %||%
            check_central(input$slaughter_sens_dist, se_central, se_min, se_max,
                          paste0("Slaughterhouse sensitivity: central value must lie between min and max for ", label, "."))
          validation_error <- validation_error %||%
            check_kappa(input$slaughter_sens_dist, se_kappa,
                        paste0("Slaughterhouse sensitivity: kappa >= 2 for ", label, "."))
        }
      } else {
        validation_error <- validation_error %||%
          check_min_max(input$min_sens_slaughter, input$max_sens_slaughter, "Slaughterhouse sensitivity: min <= max.")
        validation_error <- validation_error %||%
          check_central(input$slaughter_sens_dist, input$mean_sens_slaughter,
                        input$min_sens_slaughter, input$max_sens_slaughter,
                        "Central slaughterhouse sensitivity must lie between min and max.")
        validation_error <- validation_error %||%
          check_kappa(input$slaughter_sens_dist, input$slaughter_sens_kappa,
                      "Beta concentration for slaughterhouse sensitivity must be >= 2.")
        validation_error <- validation_error %||%
          check_unit_interval(
            c(input$min_sens_slaughter, input$max_sens_slaughter,
              if (input$slaughter_sens_dist %in% c("triangulaire", "betapert", "beta", "fixe"))
                input$mean_sens_slaughter else NULL),
            "Slaughterhouse-sensitivity parameters"
          )
      }

      if (sp_by_age_input) {
        for (key in SLAUGHTER_AGE_KEYS) {
          label <- SLAUGHTER_AGE_LABELS[[key]]
          sp_min <- input[[paste0("slaughter_sp_", key, "_min")]]
          sp_central <- input[[paste0("slaughter_sp_", key, "_central")]]
          sp_max <- input[[paste0("slaughter_sp_", key, "_max")]]
          sp_kappa <- input[[paste0("slaughter_sp_", key, "_kappa")]]

          sp_required <- c(sp_min, sp_max)
          if (input$slaughter_spec_dist %in% c("triangulaire", "betapert", "beta", "fixe")) {
            sp_required <- c(sp_required, sp_central)
          }
          if (length(sp_required) == 0L || any(!is.finite(sp_required)) ||
              any(sp_required < 0 | sp_required > 1)) {
            validation_error <- validation_error %||%
              paste0("Invalid slaughterhouse-specificity parameters for ", label, ".")
          }
          validation_error <- validation_error %||%
            check_min_max(sp_min, sp_max, paste0("Slaughterhouse specificity: min <= max for ", label, "."))
          validation_error <- validation_error %||%
            check_central(input$slaughter_spec_dist, sp_central, sp_min, sp_max,
                          paste0("Slaughterhouse specificity: central value must lie between min and max for ", label, "."))
          validation_error <- validation_error %||%
            check_kappa(input$slaughter_spec_dist, sp_kappa,
                        paste0("Slaughterhouse specificity: kappa >= 2 for ", label, "."))
        }
      } else {
        validation_error <- validation_error %||%
          check_min_max(input$min_spec_slaughter, input$max_spec_slaughter, "Slaughterhouse specificity: min <= max.")
        validation_error <- validation_error %||%
          check_central(input$slaughter_spec_dist, input$mean_spec_slaughter,
                        input$min_spec_slaughter, input$max_spec_slaughter,
                        "Central slaughterhouse specificity must lie between min and max.")
        validation_error <- validation_error %||%
          check_kappa(input$slaughter_spec_dist, input$slaughter_spec_kappa,
                      "Beta concentration for slaughterhouse specificity must be >= 2.")
        validation_error <- validation_error %||%
          check_unit_interval(
            c(input$min_spec_slaughter, input$max_spec_slaughter,
              if (input$slaughter_spec_dist %in% c("triangulaire", "betapert", "beta", "fixe"))
                input$mean_spec_slaughter else NULL),
            "Slaughterhouse-specificity parameters"
          )
      }
    }

    if (classic_active_input && identical(input$diagnostic_pathway %||% "individual", "individual")) {
      validation_error <- validation_error %||% check_min_max(input$sens_min_test1, input$sens_max_test1, "Test-1 sensitivity: min <= max.")
      validation_error <- validation_error %||% check_central(input$sens_test1_dist, input$sens_central_test1, input$sens_min_test1, input$sens_max_test1, "Central Test-1 sensitivity must lie between min and max.")
      validation_error <- validation_error %||% check_kappa(input$sens_test1_dist, input$sens_kappa_test1, "Beta concentration for Test-1 sensitivity must be >= 2.")
      validation_error <- validation_error %||% check_unit_interval(c(input$sens_min_test1, input$sens_max_test1, if (input$sens_test1_dist %in% c("triangulaire", "betapert", "beta", "fixe")) input$sens_central_test1 else NULL), "Test-1 sensitivity parameters")

      validation_error <- validation_error %||% check_min_max(input$spec_min_test1, input$spec_max_test1, "Test-1 specificity: min <= max.")
      validation_error <- validation_error %||% check_central(input$spec_test1_dist, input$spec_central_test1, input$spec_min_test1, input$spec_max_test1, "Central Test-1 specificity must lie between min and max.")
      validation_error <- validation_error %||% check_kappa(input$spec_test1_dist, input$spec_kappa_test1, "Beta concentration for Test-1 specificity must be >= 2.")
      validation_error <- validation_error %||% check_unit_interval(c(input$spec_min_test1, input$spec_max_test1, if (input$spec_test1_dist %in% c("triangulaire", "betapert", "beta", "fixe")) input$spec_central_test1 else NULL), "Test-1 specificity parameters")
    }

    if (classic_active_input && identical(input$diagnostic_pathway %||% "individual", "sample_pool")) {
      validation_error <- validation_error %||% check_min_max(input$pool_sens_min, input$pool_sens_max, "Pool-test sensitivity: min <= max.")
      validation_error <- validation_error %||% check_central(input$pool_sens_dist, input$pool_sens_central, input$pool_sens_min, input$pool_sens_max, "Central pool-test sensitivity must lie between min and max.")
      validation_error <- validation_error %||% check_kappa(input$pool_sens_dist, input$pool_sens_kappa, "Beta concentration for pool-test sensitivity must be >= 2.")
      validation_error <- validation_error %||% check_unit_interval(c(input$pool_sens_min, input$pool_sens_max, if (input$pool_sens_dist %in% c("triangulaire", "betapert", "beta", "fixe")) input$pool_sens_central else NULL), "Pool-test sensitivity parameters")
      validation_error <- validation_error %||% check_min_max(input$pool_spec_min, input$pool_spec_max, "Pool-test specificity: min <= max.")
      validation_error <- validation_error %||% check_central(input$pool_spec_dist, input$pool_spec_central, input$pool_spec_min, input$pool_spec_max, "Central pool-test specificity must lie between min and max.")
      validation_error <- validation_error %||% check_kappa(input$pool_spec_dist, input$pool_spec_kappa, "Beta concentration for pool-test specificity must be >= 2.")
      validation_error <- validation_error %||% check_unit_interval(c(input$pool_spec_min, input$pool_spec_max, if (input$pool_spec_dist %in% c("triangulaire", "betapert", "beta", "fixe")) input$pool_spec_central else NULL), "Pool-test specificity parameters")
    }
    if (bulk_milk_enabled_input()) {
      validation_error <- validation_error %||% check_min_max(input$bulk_milk_sens_min, input$bulk_milk_sens_max, "Bulk-milk sensitivity: min <= max.")
      validation_error <- validation_error %||% check_central(input$bulk_milk_sens_dist, input$bulk_milk_sens_central, input$bulk_milk_sens_min, input$bulk_milk_sens_max, "Central bulk-milk sensitivity must lie between min and max.")
      validation_error <- validation_error %||% check_kappa(input$bulk_milk_sens_dist, input$bulk_milk_sens_kappa, "Beta concentration for bulk-milk sensitivity must be >= 2.")
      validation_error <- validation_error %||% check_unit_interval(c(input$bulk_milk_sens_min, input$bulk_milk_sens_max, if (input$bulk_milk_sens_dist %in% c("triangulaire", "betapert", "beta", "fixe")) input$bulk_milk_sens_central else NULL), "Bulk-milk sensitivity parameters")
      validation_error <- validation_error %||% check_min_max(input$bulk_milk_spec_min, input$bulk_milk_spec_max, "Bulk-milk specificity: min <= max.")
      validation_error <- validation_error %||% check_central(input$bulk_milk_spec_dist, input$bulk_milk_spec_central, input$bulk_milk_spec_min, input$bulk_milk_spec_max, "Central bulk-milk specificity must lie between min and max.")
      validation_error <- validation_error %||% check_kappa(input$bulk_milk_spec_dist, input$bulk_milk_spec_kappa, "Beta concentration for bulk-milk specificity must be >= 2.")
      validation_error <- validation_error %||% check_unit_interval(c(input$bulk_milk_spec_min, input$bulk_milk_spec_max, if (input$bulk_milk_spec_dist %in% c("triangulaire", "betapert", "beta", "fixe")) input$bulk_milk_spec_central else NULL), "Bulk-milk specificity parameters")
    }

    validation_error <- validation_error %||% check_min_max(input$sens_min_test2, input$sens_max_test2, "Test-2 sensitivity: min <= max.")
    validation_error <- validation_error %||% check_central(input$sens_test2_dist, input$sens_central_test2, input$sens_min_test2, input$sens_max_test2, "Central Test-2 sensitivity must lie between min and max.")
    validation_error <- validation_error %||% check_kappa(input$sens_test2_dist, input$sens_kappa_test2, "Beta concentration for Test-2 sensitivity must be >= 2.")
    validation_error <- validation_error %||% check_unit_interval(c(input$sens_min_test2, input$sens_max_test2, if (input$sens_test2_dist %in% c("triangulaire", "betapert", "beta", "fixe")) input$sens_central_test2 else NULL), "Test-2 sensitivity parameters")

    validation_error <- validation_error %||% check_min_max(input$spec_min_test2, input$spec_max_test2, "Test-2 specificity: min <= max.")
    validation_error <- validation_error %||% check_central(input$spec_test2_dist, input$spec_central_test2, input$spec_min_test2, input$spec_max_test2, "Central Test-2 specificity must lie between min and max.")
    validation_error <- validation_error %||% check_kappa(input$spec_test2_dist, input$spec_kappa_test2, "Beta concentration for Test-2 specificity must be >= 2.")
    validation_error <- validation_error %||% check_unit_interval(c(input$spec_min_test2, input$spec_max_test2, if (input$spec_test2_dist %in% c("triangulaire", "betapert", "beta", "fixe")) input$spec_central_test2 else NULL), "Test-2 specificity parameters")

    if (is.null(validation_error) && classic_active_input && identical(input$test1_sampling_mode, "percent") && (!scalar_finite(input$test1_sample_percent) || input$test1_sample_percent < 0 || input$test1_sample_percent > 100)) validation_error <- "The cattle-sampling percentage must be numeric and between 0 and 100."
    if (is.null(validation_error) && classic_active_input && identical(input$test1_sampling_mode, "fixed") && (!scalar_finite(input$test1_sample_n) || input$test1_sample_n < 1 || input$test1_sample_n != floor(input$test1_sample_n))) validation_error <- "The number of cattle sampled must be an integer >= 1."

    if (is.null(validation_error) && (!scalar_finite(input$cost_test2) || input$cost_test2 < 0)) validation_error <- "Unit cost of Test 2 must be numeric and >= 0."
    if (is.null(validation_error) && classic_active_input && (!scalar_finite(input$cost_test1) || input$cost_test1 < 0)) validation_error <- "Cost per primary conventional-testing unit must be numeric and >= 0."
    if (is.null(validation_error) && bulk_milk_enabled_input() && (!scalar_finite(input$cost_bulk_milk) || input$cost_bulk_milk < 0)) validation_error <- "Cost per bulk-milk test must be numeric and >= 0."
    if (is.null(validation_error) && (!scalar_finite(input$cost_vet_transport) || input$cost_vet_transport < 0)) validation_error <- "Veterinary travel cost must be numeric and >= 0."
    if (is.null(validation_error) && (!scalar_finite(input$cost_sample_collection) || input$cost_sample_collection < 0)) validation_error <- "Sampling cost must be numeric and >= 0."
    if (is.null(validation_error) && input$cost_bovine_slaughtered_dist == "fixe" && (!scalar_finite(input$cost_bovine_slaughtered) || input$cost_bovine_slaughtered < 0)) validation_error <- "Deterministic price per slaughtered animal must be numeric and >= 0."
    if (is.null(validation_error) && input$cost_bovine_slaughtered_dist == "normal_pos" && (!scalar_finite(input$cost_bovine_slaughtered_mean) || !scalar_finite(input$cost_bovine_slaughtered_sd) || input$cost_bovine_slaughtered_mean < 0 || input$cost_bovine_slaughtered_sd < 0)) validation_error <- "Mean and SD of slaughtered-animal value must be numeric and >= 0."

    if (!is.null(validation_error)) {
      run_status_text("Parameter error.")
      showModal(modalDialog(title = "Parameter error", validation_error, easyClose = TRUE))
      return(NULL)
    }
    
    tryCatch({
      run_status_text("Simulation started: reading files and calculating...")
      log_step("RUN RECEIVED — start reading files")
      
      res <- withProgress(message = "Preparation", value = 0, {
        setProgress(value = 0.04, detail = "Reading individual inventory...")
        log_step("Read individual inventory")
        tub_raw <- read_inventory_file(
          input$tub_file$datapath,
          herd_col = input$inventory_herd_col,
          birth_col = input$inventory_birth_col,
          animal_col = input$inventory_animal_col %||% "",
          category_col = input$inventory_category_col %||% ""
        )
        log_step(paste("Individual inventory read -", nrow(tub_raw), "animals"))

        setProgress(value = 0.08, detail = "Reading slaughterhouse file...")
        slaughter_raw <- if (isTRUE(input$consider_slaughter)) {
          log_step("Read slaughterhouse file")
          x <- read_slaughter_file(
            input$slaughter_file$datapath,
            use_age = identical(input$slaughter_se_age_mode %||% "global", "age") || identical(input$slaughter_sp_age_mode %||% "global", "age"),
            herd_col = input$slaughter_herd_col,
            year_col = input$slaughter_year_col,
            total_col = input$slaughter_total_col %||% "",
            file_name = input$slaughter_file$name
          )
          log_step(paste("Slaughterhouse file read -", nrow(x), "rows"))
          x
        } else {
          NULL
        }
        
        setProgress(value = 0.11, detail = "Reading optional herd-exclusion file...")
        log_step("Read optional herd-exclusion file")
        extension8_raw <- if (is.null(input$extension_file)) {
          NULL
        } else {
          read_exclusion_file(
            input$extension_file$datapath,
            herd_col = input$exclusion_herd_col
          )
        }
        log_step(if (is.null(extension8_raw)) "No herd-exclusion file" else paste("Herd-exclusion file read —", nrow(extension8_raw), "rows"))

        dairy_raw <- if (bulk_milk_enabled_input() &&
                         identical(input$dairy_identification_source %||% "inventory_category", "separate_file")) {
          log_step("Read dairy-herd file")
          read_dairy_herds_file(
            input$dairy_herds_file$datapath,
            file_name = input$dairy_herds_file$name,
            herd_col = input$dairy_herd_col
          )
        } else {
          NULL
        }
        log_step(if (is.null(dairy_raw)) "No separate dairy-herd file used" else paste("Dairy-herd file read —", nrow(dairy_raw), "rows"))
        
        p_run <- params()

        if (isTRUE(p_run$use_movements)) {
          setProgress(value = 0.15, detail = "Reading movement file with data.table::fread...")
          log_step("Read movement file")
          # Fichier potentiellement très volumineux : seules les quatre colonnes
          # associées par l'utilisateur sont lues et renommées en variables internes
          # génériques avant la préparation épidémiologique.
          mouvements_raw <- read_movements_file(
            input$movements_file$datapath,
            source_col = input$movement_source_col,
            destination_col = input$movement_destination_col,
            year_col = input$movement_year_col,
            n_animals_col = input$movement_n_col
          )
          log_step(paste("Movement file read —", nrow(mouvements_raw), "rows"))
        } else {
          mouvements_raw <- NULL
          setProgress(value = 0.15, detail = "Between-herd movements disabled for this scenario...")
          log_step("Movement simulation disabled")
        }
        
        setProgress(value = 0.20, detail = "Preparing demography and validating files...")
        log_step("Static preparation")
        static_started <- Sys.time()
        prepared_static <- prepare_simulation_static(
          tub_raw, extension8_raw, mouvements_raw, slaughter_raw, dairy_raw, p_run,
          progress_callback = function(frac, detail) {
            setProgress(value = 0.20 + 0.25 * frac, detail = detail)
            log_step(paste0("Static preparation - ", detail))
          }
        )
        log_step(paste0(
          "Static preparation completed in ",
          round(as.numeric(difftime(Sys.time(), static_started, units = "secs")), 1),
          " s"
        ))
        # L'optimisation peut réutiliser directement ces objets statiques. On ne
        # conserve donc pas une deuxième copie logique des gros fichiers bruts en RAM.
        last_input_bundle(list(prepared_static = prepared_static))
        setProgress(value = 0.48, detail = "Monte Carlo initialization followed by annual simulation...")
        log_step("Start simulation")
        out <- run_simulation(
          tub_raw, extension8_raw, mouvements_raw, slaughter_raw, dairy_raw, p_run,
          prepared_static = prepared_static,
          progress_callback = function(frac, detail) {
            setProgress(value = 0.48 + 0.50 * max(0, min(1, frac)), detail = detail)
          }
        )
        log_step("End simulation")
        out
      })
      
      sim_results(res)
      optimization_status("Current scenario available. Choose the parameters to vary, then evaluate strategies.")
      run_status_text("Simulation completed. Results are displayed in tab 3. Results.")
      showNotification("Simulation completed.", type = "message", duration = 8)
      updateTabItems(session, "tabs", "results")
    }, error = function(e) {
      sim_results(NULL)
      optimization_results(NULL)
      optimization_repetitions(NULL)
      optimization_status("Current scenario unavailable: correct the error and run the simulation again.")
      run_status_text("Error while reading files or running the simulation.")
      showModal(modalDialog(
        title = "Error while reading files or running the simulation",
        tags$pre(bovine_public_error_message(e, "main simulation")),
        easyClose = TRUE,
        size = "l"
      ))
    })
  }, ignoreInit = TRUE)
  


  output$optimization_current_scenario_ui <- renderUI({
    res <- sim_results()
    if (is.null(res)) {
      return(tags$div(class = "status-panel status-info", "No current scenario is available yet. Define and run a scenario in Step 2 first."))
    }
    p <- res$params
    program <- as.character(p$surveillance_program %||% "serology_only")
    pathway <- as.character(p$diagnostic_pathway %||% "individual")
    program_label <- switch(
      program,
      serology_only = "Serology only",
      bulk_only = "Bulk milk only",
      combined = "Combined: bulk milk in dairy herds + serology in non-dairy herds",
      program
    )
    pathway_label <- switch(pathway, individual = "Individual testing", sample_pool = "Sample pools", pathway)
    sampling_label <- optimization_sampling_label(
      p$test1_sampling_mode %||% "fixed", p$test1_sample_n %||% NA_integer_, p$test1_sample_percent %||% NA_real_
    )
    follow_label <- optimization_sampling_label(
      p$bulk_followup_sampling_mode %||% "all", p$bulk_followup_sample_n %||% NA_integer_, p$bulk_followup_sample_percent %||% NA_real_
    )
    rows <- list(
      tags$tr(tags$td(tags$strong("Surveillance programme")), tags$td(program_label)),
      tags$tr(tags$td(tags$strong("Simulation horizon")), tags$td(paste0(as.integer(p$n_years), " years"))),
      tags$tr(tags$td(tags$strong("Monte Carlo repetitions")), tags$td(as.integer(p$n_rep))),
      tags$tr(tags$td(tags$strong("Requested repetition workers")), tags$td(as.integer(p$rep_workers %||% 1L)))
    )
    if (program != "bulk_only") {
      rows <- c(rows, list(
        tags$tr(tags$td(tags$strong("Number of rotation groups")), tags$td(as.integer(p$group_divisor))),
        tags$tr(tags$td(tags$strong("Diagnostic pathway")), tags$td(pathway_label)),
        tags$tr(tags$td(tags$strong("Conventional sampling rule")), tags$td(sampling_label))
      ))
      if (identical(pathway, "sample_pool")) {
        rows <- c(rows, list(tags$tr(tags$td(tags$strong("Maximum number of cattle per pool")), tags$td(as.integer(p$sample_pool_size)))))
      }
    }
    if (program != "serology_only") {
      rows <- c(rows, list(
        tags$tr(tags$td(tags$strong("Annual proportion of dairy herds in the rotation (%)")), tags$td(paste0(format(as.numeric(p$bulk_milk_annual_percent), trim = TRUE), "%"))),
        tags$tr(tags$td(tags$strong("Bulk-milk follow-up sampling rule")), tags$td(follow_label))
      ))
    }
    rows <- c(rows, list(
      tags$tr(tags$td(tags$strong("Slaughterhouse surveillance")), tags$td(if (isTRUE(p$consider_slaughter)) "Enabled" else "Disabled")),
      tags$tr(tags$td(tags$strong("Currency")), tags$td(resolve_currency_code(p$currency_code %||% "EUR")))
    ))
    tags$table(class = "table table-condensed table-striped", do.call(tags$tbody, rows))
  })

  output$optimization_candidate_count_ui <- renderUI({
    res <- sim_results()
    if (is.null(res)) {
      return(tags$div(class = "status-panel status-info", "Run the current scenario in Step 2 first."))
    }
    program <- as.character(res$params$surveillance_program %||% "serology_only")
    pathway <- as.character(res$params$diagnostic_pathway %||% "individual")
    count_values <- function(txt, label, integer = TRUE, lo = 1, hi = Inf) {
      length(parse_optimization_grid(txt, label, integer = integer, min_value = lo, max_value = hi))
    }
    vary_any <-
      (program != "bulk_only" && (isTRUE(input$opt_vary_group_divisor) || isTRUE(input$opt_vary_sample_size) ||
        (identical(pathway, "sample_pool") && isTRUE(input$opt_vary_pool_size)))) ||
      (program != "serology_only" && (isTRUE(input$opt_vary_bulk_percent) || isTRUE(input$opt_vary_bulk_followup_size)))
    if (!vary_any) {
      return(tags$div(class = "status-panel status-warn", "Select at least one parameter to vary."))
    }
    estimate <- tryCatch({
      n <- 1L
      if (program != "bulk_only") {
        if (isTRUE(input$opt_vary_group_divisor)) n <- n * count_values(input$opt_group_divisors, "Number of rotation groups", TRUE, 1, 15)
        if (isTRUE(input$opt_vary_sample_size)) n <- n * count_values(input$opt_sample_sizes, "Maximum cattle sampled per selected herd", TRUE, 1, 100000)
        if (identical(pathway, "sample_pool") && isTRUE(input$opt_vary_pool_size)) {
          n <- n * count_values(input$opt_pool_sizes, "Maximum number of cattle per pool", TRUE, 1, 1000)
        }
      }
      if (program != "serology_only") {
        if (isTRUE(input$opt_vary_bulk_percent)) n <- n * count_values(input$opt_bulk_percents, "Annual proportion of dairy herds in the rotation", FALSE, 0.1, 100)
        if (isTRUE(input$opt_vary_bulk_followup_size)) n <- n * count_values(input$opt_bulk_followup_sizes, "Maximum cattle tested at bulk-milk follow-up", TRUE, 1, 100000)
      }
      as.integer(n)
    }, error = function(e) e)
    if (inherits(estimate, "error")) {
      return(tags$div(class = "status-panel status-warn", conditionMessage(estimate)))
    }
    cls <- if (estimate > OPTIMIZATION_MAX_SCENARIOS) "status-panel status-error" else "status-panel status-info"
    msg <- paste0(estimate, " candidate combination(s)")
    if (estimate > OPTIMIZATION_MAX_SCENARIOS) {
      msg <- paste0(msg, ". Maximum allowed: ", OPTIMIZATION_MAX_SCENARIOS, ". Reduce the number of values or deselect one parameter.")
    } else {
      msg <- paste0(msg, ". Parameters not selected for variation remain exactly as in the current scenario.")
    }
    tags$div(class = cls, msg)
  })

  observeEvent(input$run_optimization, {
    req(sim_results(), last_input_bundle())
    optimization_results(NULL)
    optimization_repetitions(NULL)
    optimization_status("Starting strategy evaluation...")
    base_res <- sim_results()
    bundle <- last_input_bundle()
    base_params <- base_res$params
    program <- as.character(base_params$surveillance_program %||% "serology_only")
    pathway <- as.character(base_params$diagnostic_pathway %||% "individual")

    tryCatch({
      opt_rep <- as.integer(input$opt_n_rep %||% 10L)
      if (!is.finite(opt_rep) || opt_rep < 1L || opt_rep > 10000L) {
        stop("The number of Monte Carlo repetitions per strategy must be between 1 and 10,000.", call. = FALSE)
      }

      classic_on <- !identical(program, "bulk_only")
      bulk_on <- !identical(program, "serology_only")
      vary_group <- classic_on && isTRUE(input$opt_vary_group_divisor)
      vary_sample <- classic_on && isTRUE(input$opt_vary_sample_size)
      vary_pool <- classic_on && identical(pathway, "sample_pool") && isTRUE(input$opt_vary_pool_size)
      vary_bulk <- bulk_on && isTRUE(input$opt_vary_bulk_percent)
      vary_follow <- bulk_on && isTRUE(input$opt_vary_bulk_followup_size)
      if (!any(c(vary_group, vary_sample, vary_pool, vary_bulk, vary_follow))) {
        stop("Select at least one parameter to vary before comparing strategies.", call. = FALSE)
      }

      group_vals <- if (vary_group) {
        parse_optimization_grid(input$opt_group_divisors, "Number of rotation groups", integer = TRUE, min_value = 1, max_value = 15)
      } else as.integer(base_params$group_divisor %||% 1L)
      sample_vals <- if (vary_sample) {
        parse_optimization_grid(input$opt_sample_sizes, "Maximum cattle sampled per selected herd", integer = TRUE, min_value = 1, max_value = 100000)
      } else as.integer(base_params$test1_sample_n %||% 20L)
      pool_vals <- if (vary_pool) {
        parse_optimization_grid(input$opt_pool_sizes, "Maximum number of cattle per pool", integer = TRUE, min_value = 1, max_value = 1000)
      } else as.integer(base_params$sample_pool_size %||% 5L)
      bulk_vals <- if (vary_bulk) {
        parse_optimization_grid(input$opt_bulk_percents, "Annual proportion of dairy herds in the rotation", integer = FALSE, min_value = 0.1, max_value = 100)
      } else as.numeric(base_params$bulk_milk_annual_percent %||% 20)
      follow_vals <- if (vary_follow) {
        parse_optimization_grid(input$opt_bulk_followup_sizes, "Maximum cattle tested at bulk-milk follow-up", integer = TRUE, min_value = 1, max_value = 100000)
      } else as.integer(base_params$bulk_followup_sample_n %||% 20L)

      if (any(c(length(group_vals), length(sample_vals), length(pool_vals), length(bulk_vals), length(follow_vals)) == 0L)) {
        stop("Each selected parameter must contain at least one value to compare.", call. = FALSE)
      }

      grid <- tidyr::crossing(
        group_divisor = group_vals,
        sample_n = sample_vals,
        pool_size = pool_vals,
        bulk_pct = bulk_vals,
        bulk_followup_n = follow_vals
      )
      if (nrow(grid) > OPTIMIZATION_MAX_SCENARIOS) {
        stop(
          paste0(
            "The grid contains ", nrow(grid), " combinations, above the allowed maximum (",
            OPTIMIZATION_MAX_SCENARIOS, "). Reduce the number of values or the number of parameters varied."
          ),
          call. = FALSE
        )
      }

      grid <- grid %>% mutate(is_baseline = FALSE, scenario_id = paste0("Scenario ", row_number()))
      candidates <- grid
      if (isTRUE(input$opt_include_baseline)) {
        baseline_row <- tibble::tibble(
          group_divisor = as.integer(base_params$group_divisor %||% 1L),
          sample_n = as.integer(base_params$test1_sample_n %||% 20L),
          pool_size = as.integer(base_params$sample_pool_size %||% 5L),
          bulk_pct = as.numeric(base_params$bulk_milk_annual_percent %||% 20),
          bulk_followup_n = as.integer(base_params$bulk_followup_sample_n %||% 20L),
          is_baseline = TRUE,
          scenario_id = "Current"
        )
        candidates <- dplyr::bind_rows(baseline_row, candidates)
      }

      opt_static <- bundle$prepared_static
      if (is.null(opt_static) || !identical(opt_static$signature, simulation_static_signature(base_params))) {
        stop("The prepared static data are no longer compatible with the current scenario. Run the current scenario again first.", call. = FALSE)
      }

      base_key <- optimization_strategy_key(base_params)
      base_rep <- as.integer(base_params$n_rep %||% NA_integer_)
      metric_cache <- new.env(parent = emptyenv())
      rep_cache <- new.env(parent = emptyenv())
      rows <- vector("list", nrow(candidates))
      rep_rows <- vector("list", nrow(candidates))
      unique_simulations <- 0L

      optimization_status(paste0("Evaluating ", nrow(candidates), " displayed strategy/strategies..."))

      withProgress(message = "Evaluating strategies", value = 0, {
        for (i in seq_len(nrow(candidates))) {
          cand <- candidates[i, , drop = FALSE]
          p <- base_params
          p$n_rep <- opt_rep
          p$master_seed <- as.integer(base_params$master_seed)
          # Le journal détaillé n'intervient pas dans le moteur scientifique et n'est
          # pas nécessaire pour comparer les stratégies.
          p$keep_detailed_selection_log <- FALSE
          p$performance_log_max_reps <- 0L
          p$optimization_fast_mode <- TRUE

          if (!isTRUE(cand$is_baseline)) {
            if (vary_group) p$group_divisor <- as.integer(cand$group_divisor)
            if (vary_sample) {
              p$test1_sampling_mode <- "fixed"
              p$test1_sample_n <- as.integer(cand$sample_n)
            }
            if (vary_pool) p$sample_pool_size <- as.integer(cand$pool_size)
            if (vary_bulk) p$bulk_milk_annual_percent <- as.numeric(cand$bulk_pct)
            if (vary_follow) {
              p$bulk_followup_sampling_mode <- "fixed"
              p$bulk_followup_sample_n <- as.integer(cand$bulk_followup_n)
            }
          }

          key <- optimization_strategy_key(p)
          scenario_summary <- format_optimization_short_summary(
            p, baseline = isTRUE(cand$is_baseline),
            vary_group = vary_group, vary_sample = vary_sample, vary_pool = vary_pool,
            vary_bulk = vary_bulk, vary_follow = vary_follow
          )
          source_calcul <- "simulated"
          candidate_rep <- NULL

          if (isTRUE(cand$is_baseline)) {
            # Reference only: always reuse the scenario already run in Step 2.
            # This avoids an unnecessary full simulation when opt_n_rep differs.
            baseline_metrics <- optimization_scenario_metrics(
              base_res, return_rep_metrics = TRUE
            )
            candidate_rep <- baseline_metrics$per_rep
            one <- dplyr::bind_cols(
              tibble::tibble(status = "OK", error = ""),
              baseline_metrics$summary
            )
            source_calcul <- "reused — current scenario reference"
            # Cache it only when repetition counts match the candidate analysis;
            # otherwise an identical candidate must still be evaluated with opt_n_rep.
            if (is.finite(base_rep) && opt_rep == base_rep) {
              assign(key, one, envir = metric_cache)
              assign(key, candidate_rep, envir = rep_cache)
            }
          } else if (exists(key, envir = metric_cache, inherits = FALSE)) {
            one <- get(key, envir = metric_cache, inherits = FALSE)
            candidate_rep <- get(key, envir = rep_cache, inherits = FALSE)
            source_calcul <- "reused — identical parameters"
          } else if (identical(key, base_key) && is.finite(base_rep) && opt_rep == base_rep) {
            baseline_metrics <- optimization_scenario_metrics(
              base_res, return_rep_metrics = TRUE
            )
            candidate_rep <- baseline_metrics$per_rep
            one <- dplyr::bind_cols(
              tibble::tibble(status = "OK", error = ""),
              baseline_metrics$summary
            )
            assign(key, one, envir = metric_cache)
            assign(key, candidate_rep, envir = rep_cache)
            source_calcul <- "reused — current scenario"
          } else {
            unique_simulations <- unique_simulations + 1L
            simulated <- tryCatch(
              run_optimization_metrics_fast(
                opt_static, p,
                return_rep_metrics = TRUE,
                progress_callback = function(r_done, r_total) {
                  frac <- ((i - 1L) + r_done / max(1L, r_total)) / nrow(candidates)
                  setProgress(
                    value = min(1, frac),
                    detail = paste0(
                      "Combination ", i, " — repetition ", r_done, "/", r_total,
                      " (", i, "/", nrow(candidates), " displayed strategies)"
                    )
                  )
                }
              ),
              error = identity
            )
            if (inherits(simulated, "error")) {
              one <- dplyr::bind_cols(
                tibble::tibble(
                  status = "ERROR",
                  error = bovine_public_error_message(simulated, paste0("optimization combination ", i))
                ),
                optimization_empty_metrics()
              )
            } else {
              candidate_rep <- simulated$per_rep
              one <- dplyr::bind_cols(
                tibble::tibble(status = "OK", error = ""),
                simulated$summary
              )
            }
            assign(key, one, envir = metric_cache)
            assign(key, candidate_rep, envir = rep_cache)
          }

          # Keep all repetition-level outcomes in memory for a reproducible export.
          # A reused identical strategy shares trajectories; metadata says so.
          if (identical(as.character(one$status[1]), "OK")) {
            expected_rep <- if (isTRUE(cand$is_baseline)) base_rep else opt_rep
            if (is.null(candidate_rep) || nrow(candidate_rep) != expected_rep ||
                anyNA(candidate_rep$rep_id) || anyDuplicated(candidate_rep$rep_id)) {
              stop("Internal optimization export error: incomplete or duplicated per-repetition metrics.", call. = FALSE)
            }
            if (!isTRUE(all.equal(
              as.numeric(mean(candidate_rep$cumulative_cost)),
              as.numeric(one$cumulative_cost_mean[1]), tolerance = 1e-10
            )) || !isTRUE(all.equal(
              as.numeric(mean(candidate_rep$infected_herd_years)),
              as.numeric(one$infected_herd_years_mean[1]), tolerance = 1e-10
            ))) {
              stop("Internal optimization export error: per-repetition means differ from strategy summary.", call. = FALSE)
            }
            rep_rows[[i]] <- dplyr::bind_cols(
              tibble::tibble(
                scenario_id = as.character(cand$scenario_id[1]),
                is_baseline = isTRUE(cand$is_baseline),
                calculation_source = source_calcul
              )[rep(1L, nrow(candidate_rep)), , drop = FALSE],
              candidate_rep
            )
          }

          actual <- tibble::tibble(
            scenario_summary = scenario_summary,
            classic_sampling_mode = if (classic_on) as.character(p$test1_sampling_mode %||% "fixed") else "not_used",
            group_divisor = if (classic_on) as.integer(p$group_divisor %||% 1L) else NA_integer_,
            sample_n = if (classic_on && identical(as.character(p$test1_sampling_mode %||% "fixed"), "fixed")) as.integer(p$test1_sample_n %||% NA_integer_) else NA_integer_,
            sample_percent = if (classic_on && identical(as.character(p$test1_sampling_mode %||% "fixed"), "percent")) as.numeric(p$test1_sample_percent %||% NA_real_) else NA_real_,
            pool_size = if (classic_on && identical(pathway, "sample_pool")) as.integer(p$sample_pool_size %||% NA_integer_) else NA_integer_,
            bulk_pct = if (bulk_on) as.numeric(p$bulk_milk_annual_percent %||% NA_real_) else NA_real_,
            bulk_followup_mode = if (bulk_on) as.character(p$bulk_followup_sampling_mode %||% "all") else "not_used",
            bulk_followup_n = if (bulk_on && identical(as.character(p$bulk_followup_sampling_mode %||% "all"), "fixed")) as.integer(p$bulk_followup_sample_n %||% NA_integer_) else NA_integer_,
            bulk_followup_percent = if (bulk_on && identical(as.character(p$bulk_followup_sampling_mode %||% "all"), "percent")) as.numeric(p$bulk_followup_sample_percent %||% NA_real_) else NA_real_,
            calculation_source = source_calcul,
            repetitions = if (isTRUE(cand$is_baseline)) base_rep else opt_rep
          )
          rows[[i]] <- dplyr::bind_cols(
            cand %>% select(scenario_id, is_baseline), actual, one
          )
          setProgress(value = i / nrow(candidates), detail = paste0("Combination ", i, " completed"))
        }
      })

      result <- dplyr::bind_rows(rows) %>%
        mutate(
          currency = resolve_currency_code(base_params$currency_code %||% "EUR")
        )
      validate_optimization_sample_size_response(result)
      result <- mark_pareto_cost_burden(result)
      result <- mark_knee_cost_burden(result)
      repetition_data <- dplyr::bind_rows(rep_rows)
      optimization_repetitions(repetition_data)
      optimization_results(result)
      optimization_status(
        paste0(
          "Evaluation complete: ", nrow(result), " displayed strategy/strategies, ",
          unique_simulations, " simulation(s) actually run."
        )
      )
    }, error = function(e) {
      optimization_results(NULL)
      optimization_repetitions(NULL)
      optimization_status("Error while evaluating strategies.")
      showModal(modalDialog(
        title = "Error during strategy comparison",
        tags$pre(bovine_public_error_message(e, "cost-performance optimization")), easyClose = TRUE, size = "l"
      ))
    })
  }, ignoreInit = TRUE)

  output$optimization_summary_ui <- renderUI({
    status <- optimization_status()
    res <- optimization_results()
    if (is.null(res)) {
      return(tags$div(class = "status-panel status-info", status))
    }

    ok_all <- res %>%
      filter(status == "OK", is.finite(cumulative_cost_mean), is.finite(infected_herd_years_mean))
    ok <- ok_all %>% filter(!is_baseline)
    if (nrow(ok) == 0L) {
      return(tags$div(class = "status-panel status-warn", "No candidate strategy was evaluated successfully."))
    }

    currency <- unique(ok_all$currency)[1]
    fmt_cost <- function(x) paste0(format(round(x, 0), big.mark = " ", scientific = FALSE), " ", currency)
    fmt_hse <- function(x) scales::percent(x, accuracy = 0.1)
    fmt_burden <- function(x) format(round(x, 1), big.mark = " ", scientific = FALSE)

    strategy_metrics <- function(row) {
      metrics <- list()
      if ("group_divisor" %in% names(row) && is.finite(as.numeric(row$group_divisor[1]))) {
        metrics[[length(metrics) + 1L]] <- list(
          label = "Rotation groups",
          value = as.character(as.integer(row$group_divisor[1]))
        )
      }
      if ("sample_n" %in% names(row) && is.finite(as.numeric(row$sample_n[1]))) {
        metrics[[length(metrics) + 1L]] <- list(
          label = "Maximum cattle sampled / selected herd",
          value = as.character(as.integer(row$sample_n[1]))
        )
      }
      if ("pool_size" %in% names(row) && is.finite(as.numeric(row$pool_size[1]))) {
        metrics[[length(metrics) + 1L]] <- list(
          label = "Maximum cattle / pool",
          value = as.character(as.integer(row$pool_size[1]))
        )
      }
      if ("bulk_pct" %in% names(row) && is.finite(as.numeric(row$bulk_pct[1]))) {
        metrics[[length(metrics) + 1L]] <- list(
          label = "Annual dairy-herd rotation",
          value = paste0(format(as.numeric(row$bulk_pct[1]), trim = TRUE), "%")
        )
      }
      if ("bulk_followup_n" %in% names(row) && is.finite(as.numeric(row$bulk_followup_n[1]))) {
        metrics[[length(metrics) + 1L]] <- list(
          label = "Maximum cattle / bulk-milk follow-up",
          value = as.character(as.integer(row$bulk_followup_n[1]))
        )
      }

      metrics[[length(metrics) + 1L]] <- list(
        label = "Expected whole-programme HSe — year 1",
        value = fmt_hse(row$hse_detection_year1_expected_weighted[1])
      )
      metrics[[length(metrics) + 1L]] <- list(
        label = "Mean infected herd-years / repetition",
        value = fmt_burden(row$infected_herd_years_mean[1])
      )
      metrics[[length(metrics) + 1L]] <- list(
        label = "Mean cumulative cost / full horizon",
        value = fmt_cost(row$cumulative_cost_mean[1])
      )
      metrics
    }

    render_metric_cards <- function(metrics) {
      tags$div(
        class = "decision-metrics",
        lapply(metrics, function(m) {
          tags$div(
            class = "decision-metric",
            tags$span(class = "decision-metric-label", m$label),
            tags$span(class = "decision-metric-value", m$value)
          )
        })
      )
    }

    burden_target_error <- NULL
    burden_target <- tryCatch(
      parse_optional_budget(
        input$opt_target_infected_herd_years,
        label = "Maximum mean infected herd-years per repetition"
      ),
      error = function(e) { burden_target_error <<- conditionMessage(e); NA_real_ }
    )

    budget_error <- NULL
    budget <- tryCatch(
      parse_optional_budget(input$opt_budget_max),
      error = function(e) { budget_error <<- conditionMessage(e); NA_real_ }
    )

    # Main recommendation: geometric knee on the candidate-only
    # cost–infected-herd-years Pareto frontier.
    knee_rows <- ok %>% filter(knee)
    recommendation_panel <- if (nrow(knee_rows) > 0L) {
      knee <- knee_rows %>% arrange(cumulative_cost_mean, infected_herd_years_mean) %>% slice(1)
      strength <- suppressWarnings(max(knee_rows$knee_strength, na.rm = TRUE))

      frontier <- ok %>%
        filter(pareto) %>%
        arrange(cumulative_cost_mean, desc(infected_herd_years_mean)) %>%
        distinct(cumulative_cost_mean, infected_herd_years_mean, .keep_all = TRUE)

      knee_pos <- which(
        frontier$cumulative_cost_mean == knee$cumulative_cost_mean[1] &
          frontier$infected_herd_years_mean == knee$infected_herd_years_mean[1]
      )

      marginal_note <- NULL
      if (length(knee_pos) > 0L && knee_pos[1] > 1L) {
        previous <- frontier[knee_pos[1] - 1L, , drop = FALSE]
        herd_years_avoided <- previous$infected_herd_years_mean[1] - knee$infected_herd_years_mean[1]
        delta_cost <- knee$cumulative_cost_mean[1] - previous$cumulative_cost_mean[1]
        if (is.finite(herd_years_avoided) && herd_years_avoided > 1e-12 &&
            is.finite(delta_cost) && delta_cost >= 0) {
          marginal_per_hy <- delta_cost / herd_years_avoided
          marginal_note <- tags$div(
            class = "plain-help",
            style = "margin-top:12px; margin-bottom:0;",
            tags$strong("Economic interpretation: "),
            paste0(
              "compared with the next cheaper non-dominated strategy among the combinations evaluated, this compromise reduces the mean infection burden by ",
              fmt_burden(herd_years_avoided), " infected herd-year(s) per repetition for ",
              fmt_cost(delta_cost), " additional mean cumulative cost (about ",
              fmt_cost(marginal_per_hy), " per additional infected herd-year avoided)."
            )
          )
        }
      }

      strength_note <- if (is.finite(strength) && strength < 0.03) {
        tags$div(
          class = "plain-help",
          style = "margin-top:8px; margin-bottom:0;",
          "The geometric knee is weakly defined for this set of evaluated strategies; treat the selected point as indicative and inspect the Pareto plot."
        )
      } else NULL

      tags$div(
        class = "decision-hero",
        tags$div(class = "decision-hero-title", "Indicative cost–impact compromise among evaluated strategies"),
        tags$div(
          class = "decision-hero-subtitle",
          "Knee point of the candidate-only frontier using mean cumulative cost and mean infected herd-years per repetition. Lower values are preferable for both outcomes. Year-1 HSe is shown separately as detection ability."
        ),
        render_metric_cards(strategy_metrics(knee)),
        marginal_note,
        strength_note
      )
    } else {
      tags$div(
        class = "status-panel status-info",
        tags$strong("Indicative compromise: "),
        "no geometric knee can be identified from the current evaluated set. At least three distinct non-dominated cost–infected-herd-years points are required."
      )
    }

    # Optional budget result: among affordable strategies, choose the one with
    # the lowest mean infected herd-years.
    budget_panel <- if (!is.null(budget_error)) {
      tags$div(class = "status-panel status-warn", budget_error)
    } else if (is.finite(budget)) {
      affordable <- ok %>%
        filter(cumulative_cost_mean <= budget) %>%
        arrange(infected_herd_years_mean, cumulative_cost_mean)
      if (nrow(affordable) > 0L) {
        best <- affordable %>% slice(1)
        tags$div(
          class = "decision-secondary",
          tags$div(class = "decision-secondary-title", paste0("Lowest infection burden within budget ≤ ", fmt_cost(budget))),
          render_metric_cards(strategy_metrics(best))
        )
      } else {
        cheapest <- ok %>% arrange(cumulative_cost_mean) %>% slice(1)
        tags$div(
          class = "status-panel status-warn",
          tags$strong("Budget not sufficient for any evaluated strategy. "),
          paste0("The least expensive evaluated strategy costs ", fmt_cost(cheapest$cumulative_cost_mean[1]), ".")
        )
      }
    } else NULL

    # Optional infection-burden target: choose the least-cost strategy that
    # reaches or improves on the requested mean infected-herd-years threshold.
    burden_panel <- if (!is.null(burden_target_error)) {
      tags$div(class = "status-panel status-warn", burden_target_error)
    } else if (is.finite(burden_target)) {
      eligible <- ok %>%
        filter(infected_herd_years_mean <= burden_target) %>%
        arrange(cumulative_cost_mean, infected_herd_years_mean)
      if (nrow(eligible) > 0L) {
        best <- eligible %>% slice(1)
        tags$div(
          class = "decision-secondary",
          tags$div(
            class = "decision-secondary-title",
            paste0("Least-cost strategy with mean infected herd-years ≤ ", fmt_burden(burden_target))
          ),
          render_metric_cards(strategy_metrics(best))
        )
      } else {
        best <- ok %>% arrange(infected_herd_years_mean, cumulative_cost_mean) %>% slice(1)
        tags$div(
          class = "status-panel status-warn",
          tags$strong(paste0("The infected-herd-years target of ", fmt_burden(burden_target), " was not reached. ")),
          paste0("The lowest mean infected herd-years evaluated is ", fmt_burden(best$infected_herd_years_mean[1]), ".")
        )
      }
    } else NULL

    tags$div(
      tags$div(
        class = "plain-help",
        style = "margin-bottom:6px;",
        paste0(nrow(ok), " candidate strategy/strategies successfully evaluated. No additional simulation is used for the decision summary below.")
      ),
      recommendation_panel,
      budget_panel,
      burden_panel
    )
  })

  optimization_active_axes <- reactive({
    res <- sim_results()
    if (is.null(res)) return(character(0))
    program <- as.character(res$params$surveillance_program %||% "serology_only")
    pathway <- as.character(res$params$diagnostic_pathway %||% "individual")
    axes <- character(0)
    if (program != "bulk_only" && isTRUE(input$opt_vary_group_divisor)) axes["group_divisor"] <- "Number of rotation groups"
    if (program != "bulk_only" && isTRUE(input$opt_vary_sample_size)) axes["sample_n"] <- "Maximum cattle sampled per selected herd"
    if (program != "bulk_only" && identical(pathway, "sample_pool") && isTRUE(input$opt_vary_pool_size)) axes["pool_size"] <- "Maximum number of cattle per pool"
    if (program != "serology_only" && isTRUE(input$opt_vary_bulk_percent)) axes["bulk_pct"] <- "Annual proportion of dairy herds in the rotation (%)"
    if (program != "serology_only" && isTRUE(input$opt_vary_bulk_followup_size)) axes["bulk_followup_n"] <- "Maximum cattle tested at bulk-milk follow-up"
    axes
  })

  output$optimization_x_parameter_ui <- renderUI({
    axes <- optimization_active_axes()
    if (length(axes) == 0L) return(NULL)
    selectInput("opt_curve_x", "Parameter shown on the x-axis", choices = stats::setNames(names(axes), unname(axes)), selected = names(axes)[1])
  })

  optimization_curve_data <- reactive({
    req(optimization_results())
    dat <- optimization_results() %>% filter(status == "OK", !is_baseline)
    axes <- optimization_active_axes()
    req(length(axes) > 0L)
    xvar <- as.character(input$opt_curve_x %||% names(axes)[1])
    if (!(xvar %in% names(axes))) xvar <- names(axes)[1]
    other <- setdiff(names(axes), xvar)
    if (length(other) == 0L) {
      dat$curve_group <- "All other parameters fixed"
    } else {
      fmt_one <- function(nm, val) {
        lab <- axes[[nm]]
        if (nm == "bulk_pct") paste0(lab, " = ", format(as.numeric(val), trim = TRUE), "%")
        else paste0(lab, " = ", format(val, trim = TRUE))
      }
      dat$curve_group <- apply(dat[, other, drop = FALSE], 1, function(r) {
        paste(vapply(seq_along(other), function(j) fmt_one(other[j], r[[j]]), character(1)), collapse = " | ")
      })
    }
    list(data = dat, xvar = xvar, xlabel = unname(axes[[xvar]]))
  })

  output$optimization_pareto_plot <- renderPlot({
    req(optimization_results())
    dat <- optimization_results() %>%
      filter(status == "OK", is.finite(cumulative_cost_mean), is.finite(infected_herd_years_mean))
    validate(need(nrow(dat) > 0L, "No valid strategy is available to plot."))

    frontier <- dat %>%
      filter(pareto) %>%
      arrange(cumulative_cost_mean, desc(infected_herd_years_mean)) %>%
      distinct(cumulative_cost_mean, infected_herd_years_mean, .keep_all = TRUE)

    plot_dat <- dat %>% mutate(
      short_scenario = ifelse(is_baseline, "Current", sub("^Scenario[[:space:]]+", "S", scenario_id)),
      point_group = case_when(
        is_baseline ~ "Current scenario",
        knee ~ "Knee point",
        pareto ~ "Non-dominated strategy",
        TRUE ~ "Dominated strategy"
      )
    )
    # When strategies share identical results, collect their labels at one position.
    label_dat <- plot_dat %>%
      group_by(cumulative_cost_mean, infected_herd_years_mean) %>%
      summarise(short_scenario = paste(unique(short_scenario), collapse = ", "), .groups = "drop")

    p <- ggplot(plot_dat, aes(x = cumulative_cost_mean, y = infected_herd_years_mean)) +
      geom_segment(aes(x = cumulative_cost_p25, xend = cumulative_cost_p75,
                       y = infected_herd_years_mean, yend = infected_herd_years_mean),
                   linewidth = 0.7, alpha = 0.55, colour = "grey55") +
      geom_segment(aes(x = cumulative_cost_mean, xend = cumulative_cost_mean,
                       y = infected_herd_years_p25, yend = infected_herd_years_p75),
                   linewidth = 0.7, alpha = 0.55, colour = "grey55")

    if (nrow(frontier) > 1L) {
      p <- p + geom_line(data = frontier,
                         aes(x = cumulative_cost_mean, y = infected_herd_years_mean),
                         inherit.aes = FALSE, linewidth = 0.9, colour = "black")
    }
    categories <- c("Knee point", "Non-dominated strategy", "Current scenario", "Dominated strategy")
    p <- p +
      geom_point(aes(shape = point_group, colour = point_group), size = 4, stroke = 1.2) +
      # A reference point and an indicative knee may coincide; preserve both markers.
      geom_point(data = plot_dat %>% filter(knee & !is_baseline),
                 shape = 8, colour = "#D95F02", size = 5.5, show.legend = FALSE) +
      geom_point(data = plot_dat %>% filter(is_baseline),
                 shape = 4, colour = "#2C7FB8", size = 5.5, stroke = 1.6, show.legend = FALSE) +
      scale_shape_manual(values = c("Knee point" = 8, "Non-dominated strategy" = 16,
                                    "Current scenario" = 4, "Dominated strategy" = 1),
                         breaks = categories) +
      scale_colour_manual(values = c("Knee point" = "#D95F02", "Non-dominated strategy" = "black",
                                     "Current scenario" = "#2C7FB8", "Dominated strategy" = "grey55"),
                          breaks = categories) +
      scale_x_continuous(labels = scales::label_number(big.mark = " "),
                         expand = expansion(mult = c(0.05, 0.08))) +
      scale_y_continuous(labels = scales::label_number(big.mark = " "),
                         expand = expansion(mult = c(0.06, 0.16))) +
      labs(x = paste0("Mean cumulative cost (", unique(dat$currency)[1], ")"),
           y = "Mean cumulative infection burden (infected herd-years)", shape = NULL, colour = NULL,
           title = "Cost and infection burden",
           subtitle = "Points are indexed by strategy (S1, S2, ...); all identifiers are listed in the table below.") +
      guides(shape = guide_legend(order = 1), colour = guide_legend(order = 1)) +
      theme_minimal(base_size = 13) +
      theme(plot.title = element_text(face = "bold"), legend.position = "bottom",
            panel.grid.minor = element_blank(), plot.margin = margin(24, 38, 16, 24))

    # Labels must not obscure other labels. If ggrepel is not installed, suppress
    # overlapping labels rather than stacking unreadable text; the strategy key
    # table immediately below the plot remains the exhaustive identifier.
    if (requireNamespace("ggrepel", quietly = TRUE)) {
      p <- p + ggrepel::geom_label_repel(
        data = label_dat,
        aes(x = cumulative_cost_mean, y = infected_herd_years_mean,
            label = short_scenario),
        inherit.aes = FALSE,
        size = 3.4, fontface = "bold", colour = "grey15",
        fill = "white", alpha = 0.94,
        box.padding = 0.65, point.padding = 0.45,
        min.segment.length = 0, segment.colour = "grey55",
        seed = 123456, max.overlaps = Inf, max.time = 3,
        show.legend = FALSE
      )
    } else {
      p <- p + geom_text(
        data = label_dat,
        aes(x = cumulative_cost_mean, y = infected_herd_years_mean,
            label = short_scenario),
        inherit.aes = FALSE,
        vjust = -1.2, size = 3.3, fontface = "bold", colour = "grey15",
        check_overlap = TRUE, show.legend = FALSE
      )
    }

    burden_target <- tryCatch(parse_optional_budget(
      input$opt_target_infected_herd_years,
      label = "Maximum mean infected herd-years per repetition"), error = function(e) NA_real_)
    if (is.finite(burden_target)) {
      p <- p + geom_hline(yintercept = burden_target, linetype = "dashed",
                          linewidth = 0.7, colour = "grey30")
    }
    budget <- tryCatch(parse_optional_budget(input$opt_budget_max), error = function(e) NA_real_)
    if (is.finite(budget)) {
      p <- p + geom_vline(xintercept = budget, linetype = "dotted",
                          linewidth = 0.7, colour = "grey30")
    }
    p
  })

  output$optimization_hse_parameter_plot <- renderPlot({
    req(optimization_results())
    dat <- optimization_results() %>%
      filter(status == "OK", is.finite(hse_detection_year1_expected_weighted)) %>%
      mutate(
        short_scenario = ifelse(is_baseline, "Current", sub("^Scenario[[:space:]]+", "S", scenario_id)),
        scenario_number = suppressWarnings(as.integer(sub("^Scenario[[:space:]]+", "", scenario_id))),
        point_type = ifelse(is_baseline, "Current scenario", "Evaluated strategy")
      ) %>%
      arrange(is_baseline, scenario_number)
    validate(need(nrow(dat) > 0L, "No valid HSe estimates are available."))
    dat$short_scenario <- factor(dat$short_scenario, levels = unique(dat$short_scenario))
    upper <- suppressWarnings(max(c(dat$hse_detection_year1_expected_weighted,
                                    dat$hse_detection_year1_expected_p75), na.rm = TRUE))
    if (!is.finite(upper)) upper <- 0.1
    y_top <- min(1, max(0.10, ceiling((upper + 0.015) * 10) / 10))

    ggplot(dat, aes(x = short_scenario, y = hse_detection_year1_expected_weighted,
                    colour = point_type)) +
      geom_errorbar(aes(ymin = hse_detection_year1_expected_p25,
                        ymax = hse_detection_year1_expected_p75),
                    width = 0.15, linewidth = 0.75, na.rm = TRUE) +
      geom_point(size = 3.7) +
      scale_colour_manual(values = c("Evaluated strategy" = "#243747",
                                     "Current scenario" = "#2C7FB8")) +
      scale_y_continuous(limits = c(0, y_top), labels = scales::percent_format(accuracy = 1),
                         expand = expansion(mult = c(0.01, 0.06))) +
      labs(x = "Strategy (see table above)",
           y = "Expected whole-programme HSe — year 1",
           colour = NULL,
           title = "Herd detection sensitivity by strategy") +
      theme_minimal(base_size = 13) +
      theme(plot.title = element_text(face = "bold"), legend.position = "bottom",
            panel.grid.minor = element_blank())
  })

  output$optimization_hse_detailed_plot <- renderPlot({
    req(optimization_results())
    metric <- as.character(input$opt_hse_curve_metric %||% "year1")
    spec <- switch(metric,
      year1 = list(mid = "hse_detection_year1_expected_weighted",
                   low = "hse_detection_year1_expected_p25", high = "hse_detection_year1_expected_p75",
                   label = "Expected whole-programme HSe — year 1"),
      whole = list(mid = "hse_expected_weighted", low = "hse_expected_p25",
                   high = "hse_expected_p75", label = "Expected whole-programme HSe — full horizon"),
      diagnostic_scenario = list(mid = "hse_diagnostic_scenario_expected_weighted",
                   low = "hse_diagnostic_scenario_expected_p25", high = "hse_diagnostic_scenario_expected_p75",
                   label = "Diagnostic HSe — all infected herds"),
      diagnostic_conditional = list(mid = "hse_diagnostic_conditional_expected_weighted",
                   low = "hse_diagnostic_conditional_expected_p25", high = "hse_diagnostic_conditional_expected_p75",
                   label = "Conditional diagnostic HSe — infected herds actually tested")
    )
    validate(need(!is.null(spec), "Select an HSe indicator."))
    dat <- optimization_results()
    validate(need(all(c(spec$mid, spec$low, spec$high) %in% names(dat)),
                  "Selected indicator is not available in this comparison."))
    dat <- dat %>% filter(status == "OK", is.finite(.data[[spec$mid]])) %>%
      mutate(short_scenario = ifelse(is_baseline, "Current",
                                     sub("^Scenario[[:space:]]+", "S", scenario_id)),
             scenario_number = suppressWarnings(as.integer(sub("^Scenario[[:space:]]+", "", scenario_id)))) %>%
      arrange(is_baseline, scenario_number)
    validate(need(nrow(dat) > 0L, "No valid HSe values are available."))
    dat$short_scenario <- factor(dat$short_scenario, levels = unique(dat$short_scenario))
    upper <- suppressWarnings(max(c(dat[[spec$mid]], dat[[spec$high]]), na.rm = TRUE))
    if (!is.finite(upper)) upper <- 0.1
    y_top <- min(1, max(0.1, ceiling((upper + 0.015)*10)/10))
    ggplot(dat, aes(x = short_scenario, y = .data[[spec$mid]])) +
      geom_errorbar(aes(ymin = .data[[spec$low]], ymax = .data[[spec$high]]),
                    width = 0.15, linewidth = 0.75, colour = "grey35", na.rm = TRUE) +
      geom_point(size = 3.5, colour = "#243747") +
      scale_y_continuous(limits = c(0, y_top),
                         labels = scales::percent_format(accuracy = 1),
                         expand = expansion(mult = c(0.01, 0.06))) +
      labs(x = "Strategy", y = spec$label,
           title = spec$label) +
      theme_minimal(base_size = 12) +
      theme(plot.title = element_text(face = "bold"), panel.grid.minor = element_blank())
  })

  output$optimization_cost_parameter_plot <- renderPlot({
    z <- optimization_curve_data(); dat <- z$data
    validate(need(nrow(dat) > 0L, "No evaluated strategies are available for this curve."))
    currency <- unique(dat$currency)[1]
    ggplot(dat, aes(x = .data[[z$xvar]], y = cumulative_cost_mean, group = curve_group)) +
      geom_linerange(aes(ymin = cumulative_cost_p25, ymax = cumulative_cost_p75), linewidth = 0.7, alpha = 0.70) +
      geom_line(linewidth = 1.0) +
      geom_point(size = 3.0) +
      geom_text(aes(label = paste0(scenario_id, "\n", scenario_summary)), vjust = -0.85, size = 2.8, fontface = "bold", check_overlap = FALSE) +
      scale_y_continuous(labels = scales::label_number(big.mark = " ")) +
      labs(x = z$xlabel, y = paste0("Mean cumulative cost over the full simulated horizon (", currency, ")"), title = paste0("Full-horizon cumulative cost vs ", z$xlabel),
           subtitle = paste0(
             if (length(unique(dat$curve_group)) > 1L) "Each line holds the other explored parameters constant. " else "",
             "For each repetition, annual costs are summed over all simulated years; point = mean across repetitions; each point is labelled with its scenario number and the parameter values varied; vertical bars = P25–P75 of those full-horizon totals."
           )) +
      facet_wrap(~curve_group, scales = "free_x", ncol = 2) +
      theme_minimal(base_size = 14) + theme(plot.title = element_text(face = "bold"), strip.text = element_text(size = 9), panel.grid.minor = element_blank())
  })

  # Human-readable scenario key: presentation only. The full optimization_results
  # object and all scientific metrics remain intact and exportable.
  optimization_scenario_key <- reactive({
    dat <- optimization_results()
    req(dat)
    dat %>%
      mutate(scenario_number = suppressWarnings(as.integer(sub("^Scenario[[:space:]]+", "", scenario_id)))) %>%
      arrange(is_baseline, scenario_number) %>%
      transmute(
        Strategy = ifelse(is_baseline, "Current", sub("^Scenario[[:space:]]+", "S", scenario_id)),
        `Strategy settings` = ifelse(is_baseline, "Current scenario (reference)", scenario_summary),
        `Mean cattle sampled per tested herd` = sampled_cattle_per_serology_tested_herd_mean,
        `Expected HSe — year 1` = hse_detection_year1_expected_weighted,
        `Mean cumulative cost` = cumulative_cost_mean,
        `Mean infected herd-years` = infected_herd_years_mean,
        `Pareto status` = case_when(
          status != "OK" ~ "Simulation error",
          is_baseline ~ "Reference only",
          knee ~ "Pareto frontier — suggested compromise",
          pareto ~ "Pareto frontier",
          TRUE ~ "Dominated"
        ),
        `Repetitions` = repetitions
      )
  })

  output$optimization_scenario_key_table <- renderTable({
    dat <- optimization_scenario_key()
    dat$`Expected HSe — year 1` <- scales::percent(dat$`Expected HSe — year 1`, accuracy = 0.1)
    for (nm in c("Mean cumulative cost", "Mean infected herd-years")) {
      dat[[nm]] <- ifelse(is.finite(dat[[nm]]),
                          format(round(dat[[nm]], 1), big.mark = " ", scientific = FALSE, trim = TRUE),
                          "—")
    }
    # Display a concise table; retain the sampling statistic in exports and detailed results.
    dat$`Mean cattle sampled per tested herd` <- NULL
    dat
  }, striped = TRUE, bordered = FALSE, spacing = "s", rownames = FALSE, digits = 1, sanitize.text.function = htmltools::htmlEscape)

  output$optimization_precision_note <- renderUI({
    dat <- optimization_results()
    if (is.null(dat) || nrow(dat) == 0L) return(NULL)
    reps <- unique(dat$repetitions[!dat$is_baseline & dat$status == "OK"])
    reps <- reps[is.finite(reps)]
    if (length(reps) == 0L) return(NULL)
    tags$p(class = "plain-help",
           paste0("Monte Carlo repetitions per candidate: ",
                  paste(sort(reps), collapse = ", "),
                  ". Strategy rankings and the Pareto frontier may change with further repetitions; assess numerical precision before drawing final conclusions."))
  })

  output$optimization_download_ui <- renderUI({
    dat <- optimization_results()
    if (is.null(dat) || nrow(dat) == 0L) {
      return(tags$p(class = "plain-help", "Evaluate strategies to enable the Excel export."))
    }
    tagList(
      downloadButton("download_strategy_comparison", "Download comparison results (.xlsx)",
                     class = "btn-primary"),
      tags$span(style = "margin-left: 10px; color: #576474;",
                paste0(sum(!dat$is_baseline), " candidate strategies; ",
                       paste(sort(unique(dat$repetitions[!dat$is_baseline])), collapse = ", "),
                       " Monte Carlo repetitions per candidate"))
    )
  })

  output$download_strategy_comparison <- downloadHandler(
    filename = function() paste0("BovineSim_strategy_summary_", Sys.Date(), ".xlsx"),
    content = function(file) {
      all_results <- optimization_results(); req(all_results)
      per_rep <- optimization_repetitions(); req(per_rep)
      source_run <- sim_results(); req(source_run)
      workbook <- createWorkbook()

      # A readable strategy comparison instead of many diagnostic/audit worksheets.
      addWorksheet(workbook, "Strategy_Results")
      key <- optimization_scenario_key()
      # Keep the interquartile range needed to judge Monte Carlo variation,
      # without exporting a separate worksheet for each diagnostic indicator.
      variation <- all_results %>% dplyr::transmute(
        Strategy = ifelse(is_baseline, "Current", sub("^Scenario[[:space:]]+", "S", scenario_id)),
        `HSe year 1 P25` = hse_detection_year1_expected_p25,
        `HSe year 1 P75` = hse_detection_year1_expected_p75,
        `Cumulative cost P25` = cumulative_cost_p25,
        `Cumulative cost P75` = cumulative_cost_p75,
        `Infected herd-years P25` = infected_herd_years_p25,
        `Infected herd-years P75` = infected_herd_years_p75
      )
      key <- dplyr::left_join(key, variation, by = "Strategy")
      bovine_write_data(workbook, "Strategy_Results", key, withFilter = TRUE)
      freezePane(workbook, "Strategy_Results", firstRow = TRUE)
      setColWidths(workbook, "Strategy_Results", cols = seq_len(ncol(key)), widths = "auto")

      # A compact long-format sheet: exactly one row per strategy x repetition.
      # This permits paired contrasts (rep_id) and component-by-component audits.
      addWorksheet(workbook, "Replicate_Results")
      per_rep_export <- per_rep %>% dplyr::mutate(
        Strategy = ifelse(is_baseline, "Current", sub("^Scenario[[:space:]]+", "S", scenario_id))
      ) %>% dplyr::select(Strategy, scenario_id, is_baseline, calculation_source,
                          rep_id, dplyr::everything())
      bovine_write_data(workbook, "Replicate_Results", per_rep_export, withFilter = TRUE)
      freezePane(workbook, "Replicate_Results", firstRow = TRUE)
      setColWidths(workbook, "Replicate_Results",
                   cols = seq_len(ncol(per_rep_export)), widths = 18)
      setColWidths(workbook, "Replicate_Results", cols = 4, widths = 37)

      addWorksheet(workbook, "Analysis_Notes")
      notes <- tibble::tibble(
        Key = c(
          "Unit of analysis", "Replicate key", "Reference / Current",
          "Repeated identical candidates", "HSe definition",
          "Infection burden", "Cost definition", "Uncertainty",
          "Pairing limitation", "Core model version"
        ),
        Explanation = c(
          "One row for each displayed successful strategy and Monte Carlo repetition.",
          "rep_id identifies a seeded run; pair on rep_id across different candidates, but interpret the effects of divergent random number consumption cautiously.",
          "Current is reused from the Step 2 simulation; it is not an independently simulated strategy.",
          "An identical candidate may reuse Current or another candidate; calculation_source identifies the reuse. Do not count duplicate entries as independent simulations.",
          "hse_detection_year1_expected_rep = weighted expected whole-programme herd detection in year 1, undefined if there are no infected herds.",
          "infected_herd_years = sum of infected herds at annual end-stage states over the full horizon.",
          "cumulative_cost includes test, sampling/visits, and charged culling; component totals are provided separately.",
          "P25-P75 in Strategy_Results are across-repetition quartiles, NOT confidence intervals for the mean.",
          "Equal rep_id and master_seed support reproducible contrasts but do not by themselves guarantee perfect common random number coupling between all strategy-specific operations.",
          "31.13.12 scientific core; application build 2026-11-11-prepublication-ui-help-review. The prior Compare strategies replicate export and plot are retained; this build also revises Scenario layout, date confirmation and Help."
        )
      )
      bovine_write_data(workbook, "Analysis_Notes", notes, withFilter = TRUE)
      freezePane(workbook, "Analysis_Notes", firstRow = TRUE)
      setColWidths(workbook, "Analysis_Notes", cols = 1, widths = 34)
      setColWidths(workbook, "Analysis_Notes", cols = 2, widths = 105)

      # The two metadata sheets are retained for scientific traceability.
      addWorksheet(workbook, "Parameters")
      bovine_write_data(workbook, "Parameters", flatten_params_for_export(source_run$params))
      addWorksheet(workbook, "Software_Versions")
      bovine_write_data(workbook, "Software_Versions", software_versions_for_export())
      saveWorkbook(workbook, file, overwrite = TRUE)
    }
  )

  output$optimization_table <- renderDT({
    req(optimization_results())
    burden_target <- tryCatch(
      parse_optional_budget(
        input$opt_target_infected_herd_years,
        label = "Maximum mean infected herd-years per repetition"
      ),
      error = function(e) NA_real_
    )
    budget <- tryCatch(parse_optional_budget(input$opt_budget_max), error = function(e) NA_real_)

    dat <- optimization_results() %>%
      mutate(
        `Meets infected-herd-years target` = if (is.finite(burden_target)) status == "OK" & infected_herd_years_mean <= burden_target else NA,
        `Within budget` = if (is.finite(budget)) status == "OK" & cumulative_cost_mean <= budget else NA
      ) %>%
      transmute(
        Scenario = scenario_id,
        `Scenario summary` = ifelse(is_baseline, "Current scenario", scenario_summary),
        Status = status,
        Repetitions = repetitions,
        `Calculation source` = calculation_source,
        `Number of rotation groups` = group_divisor,
        `Sampling mode` = classic_sampling_mode,
        `Requested maximum cattle sampled per selected herd` = sample_n,
        `Sampling percentage` = sample_percent,
        `Maximum number of cattle per pool` = pool_size,
        `Annual proportion of dairy herds in the rotation (%)` = bulk_pct,
        `Bulk-milk follow-up mode` = bulk_followup_mode,
        `Requested maximum cattle at bulk-milk follow-up` = bulk_followup_n,
        `Bulk-milk follow-up percentage` = bulk_followup_percent,
        `Mean cumulative cost over full simulated horizon` = cumulative_cost_mean,
        `Median cumulative cost over full simulated horizon` = cumulative_cost_median,
        `Full simulated-horizon cost P25` = cumulative_cost_p25,
        `Full simulated-horizon cost P75` = cumulative_cost_p75,
        `Expected whole-programme HSe — year 1` = hse_detection_year1_expected_weighted,
        `Expected whole-programme HSe — year 1 P25` = hse_detection_year1_expected_p25,
        `Expected whole-programme HSe — year 1 P75` = hse_detection_year1_expected_p75,
        `Expected whole-programme HSe — full horizon (descriptive)` = hse_expected_weighted,
        `Expected whole-programme HSe — full horizon P25` = hse_expected_p25,
        `Expected whole-programme HSe — full horizon P75` = hse_expected_p75,
        `Expected diagnostic-scenario HSe` = hse_diagnostic_scenario_expected_weighted,
        `Expected conditional diagnostic HSe` = hse_diagnostic_conditional_expected_weighted,
        `Expected slaughterhouse HSe` = hse_slaughter_expected_weighted,
        `Year-1 expected conditional diagnostic HSe` = hse_diagnostic_conditional_year1_weighted,
        `Simulated whole-programme HSe` = hse_realized_weighted,
        `Simulated whole-programme HSe P25` = hse_realized_p25,
        `Simulated whole-programme HSe P75` = hse_realized_p75,
        `Mean cattle actually sampled in year 1` = sampled_cattle_year1_mean,
        `Mean cattle actually sampled over the horizon` = sampled_cattle_mean,
        `Median cattle actually sampled over the horizon` = sampled_cattle_median,
        `Mean cattle sampled per conventional-tested herd-year` = sampled_cattle_per_serology_tested_herd_mean,
        `Mean effective conventional sampling fraction` = effective_sampling_fraction_mean,
        `Mean infected herd-years per repetition` = infected_herd_years_mean,
        `Median infected herd-years per repetition` = infected_herd_years_median,
        `Infected herd-years P25 per repetition` = infected_herd_years_p25,
        `Infected herd-years P75 per repetition` = infected_herd_years_p75,
        `Total infected herd-years across all repetitions — audit` = infected_herd_years,
        `Non-dominated — cost vs infected herd-years` = pareto,
        `Knee point — cost vs infected herd-years` = knee,
        `Meets infected-herd-years target`,
        `Within budget`,
        Error = error
      )
    # Hide parameter columns that are not applicable to any displayed strategy.
    dat <- dat %>% select(where(~ !all(is.na(.x))))

    datatable(dat, options = list(pageLength = 25, scrollX = TRUE)) %>%
      formatPercentage(c(
        "Expected whole-programme HSe — year 1", "Expected whole-programme HSe — year 1 P25", "Expected whole-programme HSe — year 1 P75",
        "Expected whole-programme HSe — full horizon (descriptive)", "Expected whole-programme HSe — full horizon P25", "Expected whole-programme HSe — full horizon P75",
        "Expected diagnostic-scenario HSe", "Expected conditional diagnostic HSe", "Expected slaughterhouse HSe",
        "Year-1 expected conditional diagnostic HSe", "Simulated whole-programme HSe", "Simulated whole-programme HSe P25", "Simulated whole-programme HSe P75",
        "Mean effective conventional sampling fraction"
      ), 3) %>%
      formatRound(c(
        "Mean cumulative cost over full simulated horizon", "Median cumulative cost over full simulated horizon", "Full simulated-horizon cost P25", "Full simulated-horizon cost P75",
        "Mean cattle actually sampled in year 1", "Mean cattle actually sampled over the horizon", "Median cattle actually sampled over the horizon",
        "Mean cattle sampled per conventional-tested herd-year",
        "Mean infected herd-years per repetition", "Median infected herd-years per repetition",
        "Infected herd-years P25 per repetition", "Infected herd-years P75 per repetition"
      ), 1)
  })


  # Four simple indicators for readers without epidemiology training.
  # Each reports the median, minimum, 25th percentile, 75th percentile and
  # maximum across Monte Carlo repetitions. Percentiles are calculated on the
  # same run-level data as the original cards, not on annual medians.
  output$results_kpi_ui <- renderUI({
    res <- sim_results()
    if (is.null(res)) return(NULL)
    if (nrow(res$annual_outputs) == 0L ||
        nrow(res$state_summaries) == 0L) return(NULL)

    final_state <- res$state_summaries %>%
      filter(stage == "final")

    distribution_stats <- function(x) {
      values <- suppressWarnings(as.numeric(x))
      values <- values[is.finite(values)]
      if (!length(values)) return(NULL)
      qq <- as.numeric(stats::quantile(values, c(0.25, 0.50, 0.75),
                                        names = FALSE, na.rm = TRUE))
      c(min = min(values), p25 = qq[1L], median = qq[2L],
        p75 = qq[3L], max = max(values))
    }
    value_fmt <- function(x, digits = 0L) {
      if (length(x) == 0L || !is.finite(x[1L])) return("N/A")
      format(round(as.numeric(x[1L]), digits),
             big.mark = ",", nsmall = digits,
             scientific = FALSE, trim = TRUE)
    }
    median_fmt <- function(st, digits = 0L, suffix = "") {
      if (is.null(st)) return("N/A")
      paste0(value_fmt(unname(st["median"]), digits), suffix)
    }
    kpi <- function(label, value, context, st, digits = 0L) {
      stat_value <- function(k) if (is.null(st)) "N/A" else value_fmt(unname(st[k]), digits)
      mini <- function(label, key) tags$span(class = "result-kpi-stat",
        tags$span(class = "result-kpi-stat-label", label),
        tags$strong(stat_value(key)))
      tags$div(class = "result-kpi-card",
        tags$span(class = "result-kpi-label", label),
        tags$span(class = "result-kpi-value", value),
        tags$span(class = "result-kpi-detail", context),
        tags$div(class = "result-kpi-stats",
          mini("Min", "min"), mini("P25", "p25"),
          mini("P75", "p75"), mini("Max", "max"))
      )
    }

    herd_stats <- distribution_stats(final_state$nb_positive_herds)
    cattle_stats <- distribution_stats(final_state$total_positive_anim)

    # Programme-level expected sensitivity: probability of detection for an
    # infected herd in Year 1, including herd selection and any enabled routes.
    # This is a modelled probability, distinct from the realised outcome chart.
    hse_y1 <- make_herd_sensitivity_table(res$annual_summaries) %>%
      filter(Annee == 1L)
    hse_stats <- distribution_stats(100 * hse_y1$HSe_programme_complet_attendue)

    # Run-level cumulative costs: first sum years, THEN compute statistics.
    currency <- resolve_currency_code(res$params$currency_code %||% "EUR")
    cumulative_costs <- res$annual_summaries %>%
      filter(stage == "end") %>%
      group_by(rep_id) %>%
      summarise(cumulative_cost = sum(dplyr::coalesce(cost_total, 0), na.rm = TRUE),
                .groups = "drop")
    cost_stats <- distribution_stats(cumulative_costs$cumulative_cost)
    costs_zero <- !is.null(cost_stats) && isTRUE(unname(cost_stats["median"]) == 0) &&
      all(c(res$params$cost_test1 %||% 0,
            res$params$cost_test2 %||% 0,
            res$params$cost_bulk_milk %||% 0,
            res$params$cost_vet_transport %||% 0,
            res$params$cost_sample_collection %||% 0,
            res$params$cost_bovine_slaughtered %||% 0) == 0, na.rm = TRUE)

    tagList(
      tags$div(class = "results-at-a-glance-header",
        tags$strong("Simulation results at a glance"),
        tags$span(paste0(res$params$n_years %||% "—", " years · ",
                         res$params$n_rep %||% "—", " Monte Carlo repetitions"))
      ),
      tags$div(class = "result-kpi-grid",
        kpi("Infected herds at the end of the simulation",
            median_fmt(herd_stats),
            "Infected herds still present after testing and removal in the final simulated year.",
            herd_stats),
        kpi("Infected cattle at the end of the simulation",
            median_fmt(cattle_stats),
            "Infected cattle still present after the final simulated surveillance round.",
            cattle_stats),
        kpi("Herd detection sensitivity (HSe) · Year 1",
            median_fmt(hse_stats, 1L, "%"),
            "Modelled chance (%) that an infected herd is detected by the entire programme in Year 1.",
            hse_stats, 1L),
        kpi("Total simulated surveillance and control cost",
            paste0(median_fmt(cost_stats), " ", currency),
            paste0("Cumulative cost across all simulated years (", currency, ")."),
            cost_stats)
      ),
      tags$p(class = "result-kpi-footnote",
        tags$strong("How to read these values: "),
        "The large number is the median (middle result) across Monte Carlo repetitions. ",
        "Min and Max are the lowest and highest simulated values. ",
        "P25 is the 25th percentile (25% of repetitions are at or below this value); ",
        "P75 is the 75th percentile (75% are at or below this value). ",
        "The range P25–P75 contains the middle 50% of repetitions. ",
        "A final infection count of zero does not establish disease freedom."
      ),
      if (isTRUE(costs_zero)) tags$div(class = "results-cost-warning",
        tags$strong("All unit costs are currently zero. "),
        "The zero cost shown is not evidence that surveillance is free. ",
        "Enter unit costs to interpret economic results."
      )
    )
  })

  output$guided_plot_pos_herds <- renderPlot({
    req(sim_results())
    plot_box(sim_results()$state_summaries, "nb_positive_herds", "Number of infected herds", "Change in number of infected herds")
  })
  output$guided_plot_hse_expected <- renderPlot({
    req(sim_results())
    plot_herd_sensitivity(make_herd_sensitivity_table(sim_results()$annual_summaries),
                          kind = "expected", scope = "whole")
  })
  output$guided_plot_hse <- renderPlot({
    req(sim_results())
    plot_herd_sensitivity(make_herd_sensitivity_table(sim_results()$annual_summaries),
                          kind = "simulated", scope = "whole")
  })
  output$guided_plot_cost_total <- renderPlot({
    req(sim_results())
    res <- sim_results()
    plot_cost_total(res$annual_outputs, "iqr", res$params$currency_code %||% "EUR")
  })

  output$guided_annual_outputs_table <- renderDT({
    req(sim_results())
    res <- sim_results()
    x <- res$annual_outputs

    numeric_col <- function(name) {
      if (name %in% names(x)) suppressWarnings(as.numeric(x[[name]])) else rep(NA_real_, nrow(x))
    }
    fmt_count <- function(v) {
      ifelse(is.finite(v), format(round(v, 0), big.mark = " ", scientific = FALSE, trim = TRUE), "—")
    }
    fmt_pct <- function(v) {
      ifelse(is.finite(v), paste0(format(round(100 * v, 1), nsmall = 1, trim = TRUE), "%"), "—")
    }
    fmt_cost <- function(v) {
      ifelse(is.finite(v), format(round(v, 0), big.mark = " ", scientific = FALSE, trim = TRUE), "—")
    }

    out <- data.frame(
      Year = if ("period" %in% names(x)) x$period else seq_len(nrow(x)),
      check.names = FALSE
    )

    classic_enabled <- !(isTRUE(res$params$enable_bulk_milk) &&
                         identical(res$params$bulk_milk_program_mode %||% "combined", "bulk_only"))
    bulk_enabled <- isTRUE(res$params$enable_bulk_milk)

    if (classic_enabled) {
      out[["Conventional herds tested (median)"]] <- fmt_count(numeric_col("nb_serology_herds_tested_median"))
    }
    if (bulk_enabled) {
      out[["Dairy herds tested by bulk milk (median)"]] <- fmt_count(numeric_col("bulk_milk_tested_median"))
    }

    out[["Herds receiving Test 2 / follow-up (median)"]] <- fmt_count(numeric_col("nb_herds_test2_median"))
    out[["Cattle receiving Test 2 / follow-up (median)"]] <- fmt_count(numeric_col("nb_bovins_test2_median"))
    out[["Expected diagnostic HSe (median)"]] <- fmt_pct(numeric_col("hse_scenario_program_expected_median"))
    out[[paste0(
      "Total modelled cost (median, ",
      resolve_currency_code(res$params$currency_code %||% "EUR"),
      ")"
    )]] <- fmt_cost(numeric_col("cost_total_median"))

    datatable(
      out,
      rownames = FALSE,
      options = list(pageLength = 15, scrollX = TRUE, dom = "tip")
    )
  })

  output$plot_pos_herds <- renderPlot({ req(sim_results()); plot_box(sim_results()$state_summaries, "nb_positive_herds", "Number of infected herds", "Change in number of infected herds") })
  output$plot_pos_anim <- renderPlot({ req(sim_results()); plot_box(sim_results()$state_summaries, "total_positive_anim", "Number of infected cattle", "Change in number of infected cattle") })
  output$plot_new_import <- renderPlot({ req(sim_results()); plot_annual_event_box(sim_results()$annual_summaries, "nb_new_positive_herds_import", "Newly infected herds", "New herds infected through importation") })
  output$plot_transport_anim <- renderPlot({ req(sim_results()); plot_annual_event_box(sim_results()$annual_summaries, "transported_infected_anim", "Infected cattle transported", "Infected cattle present in movement flows") })
  output$plot_iqr <- renderPlot({ req(sim_results()); plot_median_iqr(sim_results()$summary_quantiles) })
  output$plot_cost_total <- renderPlot({
    req(sim_results())
    res <- sim_results()
    plot_cost_total(res$annual_outputs, input$cost_summary_stat, res$params$currency_code %||% "EUR")
  })
  output$plot_cost_breakdown <- renderPlot({
    req(sim_results())
    res <- sim_results()
    plot_cost_breakdown(res$annual_outputs, input$cost_summary_stat, res$params$currency_code %||% "EUR")
  })
  output$plot_slaughter_detection <- renderPlot({ req(isTRUE(input$consider_slaughter), sim_results()); plot_slaughter_detection(sim_results()$annual_outputs, input$slaughter_summary_stat %||% "iqr") })

  output$plot_animaux_test1 <- renderPlot({
    req(sim_results())
    plot_resultats_test(
      make_animaux_test1_table(sim_results()$annual_summaries),
      niveau = "animaux",
      numero_test = 1
    )
  })

  output$plot_troupeaux_test1 <- renderPlot({
    req(sim_results())
    plot_resultats_test(
      make_troupeaux_test1_table(sim_results()$annual_summaries),
      niveau = "herds",
      numero_test = 1
    )
  })

  output$plot_animaux_test2 <- renderPlot({
    req(sim_results())
    plot_resultats_test(
      make_animaux_test2_table(sim_results()$annual_summaries),
      niveau = "animaux",
      numero_test = 2
    )
  })

  output$plot_troupeaux_test2 <- renderPlot({
    req(sim_results())
    plot_resultats_test(
      make_troupeaux_test2_table(sim_results()$annual_summaries),
      niveau = "herds",
      numero_test = 2
    )
  })


  output$plot_animaux_diagnostic_final <- renderPlot({
    req(sim_results())
    plot_resultats_test(
      make_animaux_diagnostic_final_table(sim_results()$annual_summaries),
      niveau = "animaux",
      numero_test = "final"
    )
  })

  output$plot_troupeaux_diagnostic_final <- renderPlot({
    req(sim_results())
    plot_resultats_test(
      make_troupeaux_diagnostic_final_table(sim_results()$annual_summaries),
      niveau = "herds",
      numero_test = "final"
    )
  })


  output$plot_primary_diagnostic <- renderPlot({
    req(sim_results())
    plot_primary_diagnostic(make_primary_diagnostic_table(sim_results()$annual_summaries))
  })

  output$plot_bulk_milk_diagnostic <- renderPlot({
    req(sim_results(), isTRUE(sim_results()$params$enable_bulk_milk))
    plot_bulk_milk_diagnostic(make_primary_diagnostic_table(sim_results()$annual_summaries))
  })

  output$plot_herd_sensitivity_expected <- renderPlot({
    req(sim_results())
    plot_herd_sensitivity(make_herd_sensitivity_table(sim_results()$annual_summaries),
                          kind = "expected", scope = "all")
  })
  output$plot_herd_sensitivity <- renderPlot({
    req(sim_results())
    plot_herd_sensitivity(make_herd_sensitivity_table(sim_results()$annual_summaries),
                          kind = "simulated", scope = "all")
  })
  
  output$summary_table <- renderDT({ req(sim_results()); datatable(sim_results()$annual_summaries, options = list(pageLength = 25, scrollX = TRUE)) })
  output$annual_outputs_table <- renderDT({ req(sim_results()); datatable(sim_results()$annual_outputs, options = list(pageLength = 25, scrollX = TRUE)) })

  output$animaux_test1_table <- renderDT({
    req(sim_results())
    datatable(
      english_result_table(make_animaux_test1_table(sim_results()$annual_summaries)),
      options = list(pageLength = 25, scrollX = TRUE),
      rownames = FALSE
    )
  })

  output$troupeaux_test1_table <- renderDT({
    req(sim_results())
    datatable(
      english_result_table(make_troupeaux_test1_table(sim_results()$annual_summaries)),
      options = list(pageLength = 25, scrollX = TRUE),
      rownames = FALSE
    )
  })

  output$animaux_test2_table <- renderDT({
    req(sim_results())
    datatable(
      english_result_table(make_animaux_test2_table(sim_results()$annual_summaries)),
      options = list(pageLength = 25, scrollX = TRUE),
      rownames = FALSE
    )
  })

  output$troupeaux_test2_table <- renderDT({
    req(sim_results())
    datatable(
      english_result_table(make_troupeaux_test2_table(sim_results()$annual_summaries)),
      options = list(pageLength = 25, scrollX = TRUE),
      rownames = FALSE
    )
  })


  output$animaux_diagnostic_final_table <- renderDT({
    req(sim_results())
    datatable(
      english_result_table(make_animaux_diagnostic_final_table(sim_results()$annual_summaries)),
      options = list(pageLength = 25, scrollX = TRUE),
      rownames = FALSE
    )
  })

  output$troupeaux_diagnostic_final_table <- renderDT({
    req(sim_results())
    datatable(
      english_result_table(make_troupeaux_diagnostic_final_table(sim_results()$annual_summaries)),
      options = list(pageLength = 25, scrollX = TRUE),
      rownames = FALSE
    )
  })


  output$primary_diagnostic_table <- renderDT({
    req(sim_results())
    datatable(
      english_result_table(make_primary_diagnostic_table(sim_results()$annual_summaries)),
      options = list(pageLength = 25, scrollX = TRUE), rownames = FALSE
    )
  })

  output$herd_sensitivity_table <- renderDT({
    req(sim_results())
    tbl <- make_herd_sensitivity_table(sim_results()$annual_summaries) %>%
      mutate(
        across(
          any_of(c(
            "HSe_diagnostique_attendue_conditionnelle", "HSe_realisee_conditionnelle_diagnostic",
            "HSe_serologie_attendue_conditionnelle", "HSe_lait_tank_attendue_conditionnelle",
            "HSe_serologie_realisee_conditionnelle", "HSe_lait_tank_realisee_conditionnelle",
            "HSe_scenario_attendue_population_infectee", "HSe_scenario_realisee_population_infectee",
            "HSe_abattoir_attendue_conditionnelle", "HSe_abattoir_realisee_conditionnelle",
            "HSe_abattoir_attendue_population_infectee", "HSe_abattoir_realisee_population_infectee",
            "HSe_programme_complet_attendue", "HSe_programme_complet_realisee",
            "Proportion_resultat_positif_avant_confirmation"
          )),
          ~scales::percent(.x, accuracy = 0.1)
        )
      )
    tbl <- english_result_table(tbl)
    datatable(
      tbl,
      options = list(pageLength = 25, scrollX = TRUE),
      rownames = FALSE
    )
  })

  output$cost_diagnostic_table <- renderDT({
    req(sim_results())
    res <- sim_results()
    datatable(
      english_result_table(make_cost_diagnostic_table(res$annual_outputs, res$params$currency_code %||% "EUR")),
      options = list(pageLength = 25, scrollX = TRUE)
    )
  })
  output$economic_audit_table <- renderDT({
    req(sim_results())
    res <- sim_results()
    dat <- make_economic_audit_table(res$annual_summaries, res$params)
    datatable(
      dat,
      options = list(pageLength = 25, scrollX = TRUE),
      rownames = FALSE
    )
  })
  output$slaughter_diagnostic_table <- renderDT({
    req(isTRUE(input$consider_slaughter), sim_results())
    datatable(english_result_table(make_slaughter_diagnostic_table(sim_results()$annual_outputs)), options = list(pageLength = 25, scrollX = TRUE))
  })
  output$quantile_table <- renderDT({ req(sim_results()); datatable(sim_results()$summary_quantiles, options = list(pageLength = 25, scrollX = TRUE)) })
  output$checks_table <- renderDT({
    req(sim_results())
    epi <- sim_results()$check_summary %>% mutate(type_controle = "Epidemiology", .before = 1)
    abat <- sim_results()$slaughter_input_check %>% mutate(type_controle = "Slaughterhouse — input data", .before = 1)
    intern <- sim_results()$internal_checks %>%
      transmute(
        type_controle = "Internal identities",
        controle = controle,
        value = n_ecarts,
        statut = if_else(ok, "OK", "ERROR")
      )
    mouv <- sim_results()$movement_input_check %>% mutate(type_controle = "Movements — input data", .before = 1)
    dairy <- sim_results()$dairy_input_check %>% mutate(type_controle = "Bulk-milk surveillance - dairy-herd identification", .before = 1)
    epi_long <- epi %>% pivot_longer(-type_controle, names_to = "controle", values_to = "value") %>% mutate(statut = if_else(value == 0, "OK", "Check"))
    abat_long <- abat %>%
      pivot_longer(-type_controle, names_to = "controle", values_to = "value") %>%
      mutate(
        statut = case_when(
          controle %in% c(
            "n_slaughter_rows_missing_herd_id",
            "n_slaughter_duplicate_herd_year_rows",
            "n_slaughter_herds_not_in_model_population",
            "n_historical_slaughter_herd_years_raw_gt_current_herdsize",
            "total_historical_slaughter_cattle_above_current_herdsize"
          ) ~ if_else(suppressWarnings(as.numeric(value)) == 0, "OK", "Check"),
          TRUE ~ "Information"
        )
      )
    mouv_long <- mouv %>%
      pivot_longer(-type_controle, names_to = "controle", values_to = "value") %>%
      mutate(
        statut = case_when(
          controle %in% c(
            "n_movement_rows_source_not_in_model_population",
            "n_movement_rows_destination_not_in_model_population"
          ) ~ if_else(value == 0, "OK", "Check"),
          controle == "n_movement_duplicate_route_year_rows" ~ "Information",
          controle %in% c(
            "n_movement_rows_n_gt_source_herdsize",
            "n_movement_rows_n_gt_destination_herdsize",
            "n_source_year_totals_gt_source_herdsize"
          ) ~ "Information",
          TRUE ~ "Information"
        )
      )
    dairy_long <- dairy %>%
      mutate(across(-type_controle, as.character)) %>%
      pivot_longer(-type_controle, names_to = "controle", values_to = "value") %>%
      mutate(statut = case_when(
        controle == "n_dairy_ids_unmatched" ~ if_else(suppressWarnings(as.numeric(value)) == 0, "OK", "Check"),
        TRUE ~ "Information"
      ))
    age_long <- sim_results()$age_demography_annual %>%
      pivot_longer(-period, names_to = "controle", values_to = "value") %>%
      mutate(type_controle = paste0("Age demography — year ", period), statut = "Information") %>%
      select(type_controle, controle, value, statut)
    checks_display <- bind_rows(
      epi_long %>% mutate(value = as.character(value)),
      abat_long %>% mutate(value = as.character(value)),
      mouv_long %>% mutate(value = as.character(value)),
      dairy_long %>% mutate(value = as.character(value)),
      intern %>% mutate(value = as.character(value)),
      age_long %>% mutate(value = as.character(value))
    )
    checks_display <- checks_display %>%
      rename(Type = type_controle, Check = controle, Value = value, Status = statut)
    datatable(checks_display, options = list(pageLength = 25, scrollX = TRUE), rownames = FALSE)
  })
  output$movement_table <- renderDT({ req(sim_results()); datatable(sim_results()$movement_year_sequence, options = list(pageLength = 25, scrollX = TRUE)) })
  output$slaughter_year_table <- renderDT({
    req(sim_results())
    datatable(sim_results()$slaughter_year_sequence, options = list(pageLength = 25, scrollX = TRUE))
  })
  output$execution_info_table <- renderDT({
    req(sim_results())
    datatable(sim_results()$execution_info, options = list(dom = "t", scrollX = TRUE), rownames = FALSE)
  })
  output$timing_table <- renderDT({
    req(sim_results())
    datatable(sim_results()$timing_profile, options = list(pageLength = 25, scrollX = TRUE))
  })
  output$duplicates_table <- renderDT({ req(sim_results()); datatable(sim_results()$duplicate_check, options = list(pageLength = 25, scrollX = TRUE)) })
  
  output$download_guided_csv <- downloadHandler(
    filename = function() paste0("simplified_annual_summary_", Sys.Date(), ".csv"),
    content = function(file) {
      res <- sim_results(); req(res)
      x <- res$annual_outputs
      numeric_col <- function(name) {
        if (name %in% names(x)) suppressWarnings(as.numeric(x[[name]])) else rep(NA_real_, nrow(x))
      }
      out <- data.frame(
        Year = if ("period" %in% names(x)) x$period else seq_len(nrow(x)),
        check.names = FALSE
      )
      classic_enabled <- !(isTRUE(res$params$enable_bulk_milk) &&
                           identical(res$params$bulk_milk_program_mode %||% "combined", "bulk_only"))
      bulk_enabled <- isTRUE(res$params$enable_bulk_milk)
      if (classic_enabled) {
        out[["Conventional herds tested (median)"]] <- numeric_col("nb_serology_herds_tested_median")
      }
      if (bulk_enabled) {
        out[["Dairy herds tested by bulk milk (median)"]] <- numeric_col("bulk_milk_tested_median")
      }
      out[["Herds receiving Test 2 / follow-up (median)"]] <- numeric_col("nb_herds_test2_median")
      out[["Cattle receiving Test 2 / follow-up (median)"]] <- numeric_col("nb_bovins_test2_median")
      out[["Expected diagnostic HSe (median)"]] <- numeric_col("hse_scenario_program_expected_median")
      out[[paste0(
        "Total modelled cost (median, ",
        resolve_currency_code(res$params$currency_code %||% "EUR"),
        ")"
      )]] <- numeric_col("cost_total_median")
      readr::write_csv(bovine_sanitize_spreadsheet_data(out), file)
    }
  )

  # A second view of the SAME completed simulation; never reruns the model.
  output$download_summary_xlsx <- downloadHandler(
    filename = function() paste0("BovineSim_scientific_summary_", Sys.Date(), ".xlsx"),
    content = function(file) {
      res <- sim_results(); req(res)
      bovine_export_summary_excel(
        res, file,
        parameters_table = flatten_params_for_export(res$params),
        software_table = software_versions_for_export()
      )
    }
  )

  output$download_xlsx <- downloadHandler(
    filename = function() paste0("simulation_results_", Sys.Date(), ".xlsx"),
    content = function(file) {
      res <- sim_results(); req(res)
      wb <- createWorkbook()
      addWorksheet(wb, "annual_summaries"); bovine_write_data(wb, "annual_summaries", res$annual_summaries)
      addWorksheet(wb, "state_summaries"); bovine_write_data(wb, "state_summaries", res$state_summaries)
      addWorksheet(wb, "annual_outputs"); bovine_write_data(wb, "annual_outputs", res$annual_outputs)
      addWorksheet(wb, "summary_quantiles"); bovine_write_data(wb, "summary_quantiles", res$summary_quantiles)
      addWorksheet(wb, "checks"); bovine_write_data(wb, "checks", res$check_summary)
      addWorksheet(wb, "slaughter_input_check"); bovine_write_data(wb, "slaughter_input_check", res$slaughter_input_check)
      addWorksheet(wb, "movement_input_check"); bovine_write_data(wb, "movement_input_check", res$movement_input_check)
      addWorksheet(wb, "dairy_input_check"); bovine_write_data(wb, "dairy_input_check", res$dairy_input_check)
      if (isTRUE(res$params$enable_bulk_milk)) {
        addWorksheet(wb, "Dairy_Herds_Used")
        bovine_write_data(wb, "Dairy_Herds_Used", res$dairy_herds_used, withFilter = TRUE)
        freezePane(wb, "Dairy_Herds_Used", firstRow = TRUE)
        setColWidths(wb, "Dairy_Herds_Used", cols = seq_len(ncol(res$dairy_herds_used)), widths = "auto")
        if (!is.null(res$dairy_unmatched_ids) && nrow(res$dairy_unmatched_ids) > 0L) {
          addWorksheet(wb, "Unmatched_Dairy_IDs")
          bovine_write_data(wb, "Unmatched_Dairy_IDs", res$dairy_unmatched_ids, withFilter = TRUE)
        }
      }
      addWorksheet(wb, "internal_checks"); bovine_write_data(wb, "internal_checks", res$internal_checks)
      addWorksheet(wb, "age_demography"); bovine_write_data(wb, "age_demography", res$age_demography_annual)
      addWorksheet(wb, "demographic_turnover")
      bovine_write_data(wb, "demographic_turnover", res$demographic_turnover)
      addWorksheet(wb, "rotation_check"); bovine_write_data(wb, "rotation_check", res$rotation_check)
      addWorksheet(wb, "movement_years"); bovine_write_data(wb, "movement_years", res$movement_year_sequence)
      if (isTRUE(res$params$consider_slaughter)) {
        addWorksheet(wb, "slaughter_years")
        bovine_write_data(wb, "slaughter_years", res$slaughter_year_sequence)
      }
      addWorksheet(wb, "selection_log"); bovine_write_data(wb, "selection_log", res$selection_log, withFilter = TRUE)
      freezePane(wb, "selection_log", firstRow = TRUE)
      addWorksheet(wb, "repopulation_log"); bovine_write_data(wb, "repopulation_log", res$repopulation_log)
      addWorksheet(wb, "duplicates"); bovine_write_data(wb, "duplicates", res$duplicate_check)
      addWorksheet(wb, "realized_Se_Sp"); bovine_write_data(wb, "realized_Se_Sp", res$realized_performance)
      addWorksheet(wb, "performance_log_info"); bovine_write_data(wb, "performance_log_info", res$performance_log_info)
      addWorksheet(wb, "timing_profile"); bovine_write_data(wb, "timing_profile", res$timing_profile)
      addWorksheet(wb, "execution_info"); bovine_write_data(wb, "execution_info", res$execution_info)
      addWorksheet(wb, "cost_diagnostic"); bovine_write_data(wb, "cost_diagnostic", make_cost_diagnostic_table(res$annual_outputs, res$params$currency_code %||% "EUR"))
      addWorksheet(wb, "economic_audit"); bovine_write_data(wb, "economic_audit", make_economic_audit_table(res$annual_summaries, res$params))
      if (isTRUE(res$params$consider_slaughter)) {
        addWorksheet(wb, "slaughter_diagnostic")
        bovine_write_data(wb, "slaughter_diagnostic", make_slaughter_diagnostic_table(res$annual_outputs))
      }

      # Export diagnostique adapté aux programmes réellement activés.
      pathway <- res$params$diagnostic_pathway %||% "individual"
      classic_enabled <- classic_testing_enabled(res$params)

      primary_diag <- english_result_table(make_primary_diagnostic_table(res$annual_summaries))
      addWorksheet(wb, "Primary_Diagnostic")
      bovine_write_data(wb, "Primary_Diagnostic", primary_diag, withFilter = TRUE)
      freezePane(wb, "Primary_Diagnostic", firstRow = TRUE)
      setColWidths(wb, "Primary_Diagnostic", cols = seq_len(ncol(primary_diag)), widths = "auto")

      # Les tables Test 1 animales ne sont pertinentes que pour le testing classique individuel.
      if (classic_enabled && identical(pathway, "individual")) {
        animaux_test1 <- english_result_table(make_animaux_test1_table(res$annual_summaries))
        troupeaux_test1 <- english_result_table(make_troupeaux_test1_table(res$annual_summaries))
        addWorksheet(wb, "Animals_Test1")
        bovine_write_data(wb, "Animals_Test1", animaux_test1, withFilter = TRUE)
        freezePane(wb, "Animals_Test1", firstRow = TRUE)
        setColWidths(wb, "Animals_Test1", cols = seq_len(ncol(animaux_test1)), widths = "auto")
        addWorksheet(wb, "Herds_Test1")
        bovine_write_data(wb, "Herds_Test1", troupeaux_test1, withFilter = TRUE)
        freezePane(wb, "Herds_Test1", firstRow = TRUE)
        setColWidths(wb, "Herds_Test1", cols = seq_len(ncol(troupeaux_test1)), widths = "auto")
      }

      # Le Test 2 est toujours individuel lorsqu'il est réalisé.
      animaux_test2 <- english_result_table(make_animaux_test2_table(res$annual_summaries))
      troupeaux_test2 <- english_result_table(make_troupeaux_test2_table(res$annual_summaries))
      addWorksheet(wb, "Animals_Test2")
      bovine_write_data(wb, "Animals_Test2", animaux_test2, withFilter = TRUE)
      freezePane(wb, "Animals_Test2", firstRow = TRUE)
      setColWidths(wb, "Animals_Test2", cols = seq_len(ncol(animaux_test2)), widths = "auto")
      addWorksheet(wb, "Herds_Test2")
      bovine_write_data(wb, "Herds_Test2", troupeaux_test2, withFilter = TRUE)
      freezePane(wb, "Herds_Test2", firstRow = TRUE)
      setColWidths(wb, "Herds_Test2", cols = seq_len(ncol(troupeaux_test2)), widths = "auto")

      resultat_final_animaux <- english_result_table(make_animaux_diagnostic_final_table(res$annual_summaries))
      resultat_final_troupeaux <- english_result_table(make_troupeaux_diagnostic_final_table(res$annual_summaries))
      addWorksheet(wb, "Final_Result_Animals")
      bovine_write_data(wb, "Final_Result_Animals", resultat_final_animaux, withFilter = TRUE)
      freezePane(wb, "Final_Result_Animals", firstRow = TRUE)
      setColWidths(wb, "Final_Result_Animals", cols = seq_len(ncol(resultat_final_animaux)), widths = "auto")
      addWorksheet(wb, "Final_Result_Herds")
      bovine_write_data(wb, "Final_Result_Herds", resultat_final_troupeaux, withFilter = TRUE)
      freezePane(wb, "Final_Result_Herds", firstRow = TRUE)
      setColWidths(wb, "Final_Result_Herds", cols = seq_len(ncol(resultat_final_troupeaux)), widths = "auto")

      herd_sensitivity <- english_result_table(make_herd_sensitivity_table(res$annual_summaries))
      addWorksheet(wb, "Herd_Sensitivity")
      bovine_write_data(wb, "Herd_Sensitivity", herd_sensitivity, withFilter = TRUE)
      freezePane(wb, "Herd_Sensitivity", firstRow = TRUE)
      setColWidths(wb, "Herd_Sensitivity", cols = seq_len(ncol(herd_sensitivity)), widths = "auto")

      opt_export <- optimization_results()
      if (!is.null(opt_export) && nrow(opt_export) > 0L) {
        burden_target_export <- tryCatch(
          parse_optional_budget(
            input$opt_target_infected_herd_years,
            label = "Maximum mean infected herd-years per repetition"
          ),
          error = function(e) NA_real_
        )
        budget_export <- tryCatch(parse_optional_budget(input$opt_budget_max), error = function(e) NA_real_)
        opt_export <- opt_export %>% mutate(
          target_infected_herd_years_current = burden_target_export,
          meets_infected_herd_years_target_current = if (is.finite(burden_target_export)) {
            status == "OK" & infected_herd_years_mean <= burden_target_export
          } else NA,
          budget_current = budget_export,
          within_budget_current = if (is.finite(budget_export)) status == "OK" & cumulative_cost_mean <= budget_export else NA
        )
        addWorksheet(wb, "Strategy_Comparison")
        bovine_write_data(wb, "Strategy_Comparison", opt_export, withFilter = TRUE)
        freezePane(wb, "Strategy_Comparison", firstRow = TRUE)
        setColWidths(wb, "Strategy_Comparison", cols = seq_len(ncol(opt_export)), widths = "auto")
      }

      addWorksheet(wb, "parameters")
      params_export <- flatten_params_for_export(res$params)
      bovine_write_data(wb, "parameters", params_export)

      addWorksheet(wb, "software_versions")
      bovine_write_data(wb, "software_versions", software_versions_for_export())

      saveWorkbook(wb, file, overwrite = TRUE)
    }
  )
  
  output$download_csv <- downloadHandler(
    filename = function() paste0("simulation_annual_summaries_", Sys.Date(), ".csv"),
    content = function(file) {
      res <- sim_results(); req(res)
      readr::write_csv(bovine_sanitize_spreadsheet_data(res$annual_summaries), file)
    }
  )
}

shinyApp(ui, server)
