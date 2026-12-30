#!/usr/bin/env Rscript
# 2_event_studies.R
# Event studies: the effect year by year around each rate increase, by binding
# cell and pooled. The years before the change test for pre-trends.
# Results go to data/results/.

suppressMessages({
  library(dplyr)   # before data.table so data.table's first/last/between win
  library(data.table)
  library(fixest)
})

source(here::here("scripts", "helpers", "helpers.R"))  # paths, panel/stack builder, shared helpers

setFixest_etable(signif.code = c("***" = 0.01, "**" = 0.05, "*" = 0.1))

# Flags ----
RUN_HEADLINE_ES <- TRUE && run_section("headline_es")
RUN_POOLED_ES   <- TRUE && run_section("pooled_es")
RUN_DROP_CONTROLS_ES <- "drop_controls" %in% SECTIONS  # test, not in the paper: cell event studies without the budget shares, without the property rates, and without both. Runs only when asked for by name.
RUN_RESIDENT_SIDE_ES <- TRUE && run_section("resident_side")  # appendix: cell event studies for live and work, residents who commute out, and employed residents

# Shared setup ----
env <- build_headline_env()
panel <- env$panel
ctrls <- env$ctrls
ctrls_str <- env$ctrls_str
K_stack <- 5L

cell_levels <- c("NC", "Inc-bind", "Inc-becomes", "Inc-nobind",
                 "Dec-bind", "Dec-becomes-non", "Dec-nobind")

# Event-study stack ----
# Each town is tagged with the total increase it eventually got (its realized
# dose). If towns headed for bigger increases were already drifting before the
# change, the pre-change years will show it.
if (RUN_HEADLINE_ES || RUN_POOLED_ES || RUN_DROP_CONTROLS_ES || RUN_RESIDENT_SIDE_ES) {
  es_panel <- add_realized_dose(copy(panel), K = K_stack)

  build_es_stack <- function(data, K = K_stack) {
    treated_munis <- unique(data[cell_muni != "NC", .(muni, cohort = c_muni, cell = cell_muni)])
    nc_munis <- unique(data[cell_muni == "NC", muni])
    rbindlist(lapply(sort(unique(treated_munis$cohort)), function(cohort_year) {
      window_years <- (cohort_year - K):(cohort_year + K)
      cohort_munis <- treated_munis[cohort == cohort_year]
      if (nrow(cohort_munis) == 0) return(NULL)
      treated_rows <- data[muni %in% cohort_munis$muni & year %in% window_years]
      treated_rows[, treat_cell_muni := cell_muni]
      control_rows <- data[muni %in% nc_munis & year %in% window_years]
      control_rows[, treat_cell_muni := "NC"]
      stack_rows <- rbind(treated_rows, control_rows, fill = TRUE)
      stack_rows[, stack := cohort_year]; stack_rows[, rel := as.integer(year - cohort_year)]
      stack_rows
    }), fill = TRUE)
  }

  es_stack <- build_es_stack(es_panel)
  es_stack[, stack_muni := paste0(stack, "_", muni)]
  es_stack <- add_pre_level(es_stack)
  es_stack[, stack_year := paste0(stack, "_", year)]
  es_stack[, treat_cell_muni := factor(treat_cell_muni, levels = cell_levels)]
  es_stack[, cell_sd := factor(cell_sd, levels = cell_levels)]
  es_stack[, cell_nr := factor(cell_nr, levels = cell_levels)]
  # a missing school-district or nonresident dose means no change: 0
  es_stack[is.na(dose_sd), dose_sd := 0]
  es_stack[is.na(dose_nr), dose_nr := 0]
  # the rate level the headline regresses on: a row missing it drops there, so it drops here
  es_stack[, dose_stack := resident_eit]
}

# pull the year-by-year coefficients out of one model
event_coefs <- function(model) {
  as_tibble(model$coeftable, rownames = "term") %>%
    filter(grepl("^rel::", term)) %>%
    transmute(rel = as.integer(sub("rel::(-?\\d+):.*", "\\1", term)),
              est = Estimate, se = `Std. Error`, p = `Pr(>|t|)`)
}
# SE of an average of several years' coefficients. Rough: it treats the years as
# independent when they aren't.
mean_se <- function(ses) sqrt(mean(ses^2, na.rm = TRUE) / max(length(ses), 1))
es_formula <- function(outcome) {
  as.formula(paste0(outcome, " ~ i(rel, realized_dose_muni, ref = -1) ",
                    "+ i(cell_sd, dose_sd, ref = 'NC') + ",
                    ctrls_str, " | ", FE_STACK))
}

# Headline realized-dose ES ----
# One event study per cell, on exactly the headline's sample and controls.
if (RUN_HEADLINE_ES) local({
  outcomes <- c("log_live_and_work", "log_in_commuters", "log_total_jobs",
                "share_live_in", "share_work_outside")
  coef_rows <- list()
  summary_rows <- list()
  for (outcome in outcomes) {
    for (cell_name in setdiff(cell_levels, "NC")) {
      # dose_stack is kept only so rows the headline drops are dropped here too
      model_data <- es_stack %>%
        filter(treat_cell_muni %in% c("NC", cell_name)) %>%
        select(all_of(c("muni", "year", "stack_muni", "stack_year", FE_VARS, "treat_cell_muni",
                        "realized_dose_muni", "dose_stack", "rel",
                        "cell_sd", "dose_sd", outcome, ctrls))) %>%
        filter(complete.cases(.))
      if (nrow(model_data) == 0 || sum(model_data$treat_cell_muni == cell_name) == 0) next
      model <- tryCatch(feols(es_formula(outcome), data = model_data, cluster = ~muni),
                        error = function(e) NULL)
      if (is.null(model)) next
      coefs <- event_coefs(model)
      if (nrow(coefs) == 0) next
      coef_rows[[length(coef_rows) + 1L]] <- coefs %>%
        mutate(outcome = outcome, cell = cell_name, n = nobs(model))
      post <- filter(coefs, rel >= 0, rel <= 5)
      pre  <- filter(coefs, rel <= -2)
      wald <- wald_pretrend(model, "^rel::-[2-9]")
      summary_rows[[length(summary_rows) + 1L]] <- tibble(
        outcome = outcome, cell = cell_name,
        att_post_per_pp = round(mean(post$est, na.rm = TRUE), 3),
        att_post_se     = round(mean_se(post$se), 3),
        att_pre_per_pp  = round(mean(pre$est, na.rm = TRUE), 3),
        att_pre_se      = round(mean_se(pre$se), 3),
        wald_pre_stat   = round(wald$stat, 3),
        wald_pre_df     = wald$df,
        wald_pre_p      = round(wald$p, 4),
        n               = nobs(model),
        n_munis         = n_distinct(model_data$muni),
        r2              = round(fitstat(model, "r2",  simplify = TRUE), 4),
        wr2             = round(fitstat(model, "wr2", simplify = TRUE), 4))
    }
  }
  es_summary <- bind_rows(summary_rows)
  fwrite(bind_rows(coef_rows), file.path(RESULTS_DIR, "headline_es_coefs.csv"))
  fwrite(es_summary, file.path(RESULTS_DIR, "headline_es_att.csv"))
  print(es_summary)
})

# Cell event studies without each group of controls ----
# Do the pre-trends depend on the controls? Each cell's event study is fit on
# the same rows with the full control set, without the four budget shares,
# without the three property rates, and with no controls.
# Outputs -> data/results/headline_es_drop_controls_compare.csv
if (RUN_DROP_CONTROLS_ES) local({
  outcomes <- c("log_live_and_work", "log_in_commuters", "log_total_jobs", "share_live_in")
  share_ctrls <- c("share_police", "share_streets", "share_debt_svc", "share_intergov")
  kept_ctrls <- list(none = ctrls, shares = setdiff(ctrls, share_ctrls), property = share_ctrls, all = character(0))

  rows <- list()
  for (outcome in outcomes) {
    for (cell_name in c("Inc-bind", "Inc-becomes", "Inc-nobind")) {
      # rows are chosen on the full control set, so every fit uses the same ones
      model_data <- es_stack %>%
        filter(treat_cell_muni %in% c("NC", cell_name)) %>%
        select(all_of(c("muni", "year", "stack_muni", "stack_year", FE_VARS, "treat_cell_muni",
                        "realized_dose_muni", "dose_stack", "rel",
                        "cell_sd", "dose_sd", outcome, ctrls))) %>%
        filter(complete.cases(.))
      for (dropped in names(kept_ctrls)) {
        kept <- kept_ctrls[[dropped]]
        formula <- as.formula(paste0(outcome, " ~ i(rel, realized_dose_muni, ref = -1) ",
                                     "+ i(cell_sd, dose_sd, ref = 'NC')",
                                     if (length(kept) > 0) paste0(" + ", paste(kept, collapse = " + ")),
                                     " | ", FE_STACK))
        model <- feols(formula, data = model_data, cluster = ~muni)
        coefs <- event_coefs(model)
        wald <- wald_pretrend(model, "^rel::-[2-9]")
        rows[[length(rows) + 1L]] <- tibble(
          outcome = outcome, cell = cell_name, dropped = dropped,
          att_pre = mean(coefs$est[coefs$rel <= -2]), att_post = mean(coefs$est[coefs$rel >= 0 & coefs$rel <= 5]),
          largest_lead = max(abs(coefs$est[coefs$rel <= -2])),
          wald_pre_p = wald$p, n = nobs(model),
          r2 = fitstat(model, "r2", simplify = TRUE), within_r2 = fitstat(model, "wr2", simplify = TRUE))
      }
    }
  }
  compare <- bind_rows(rows)
  fwrite(compare, file.path(RESULTS_DIR, "headline_es_drop_controls_compare.csv"))
  print(as.data.frame(mutate(compare, across(where(is.double), ~ round(.x, 4)))))
})

# Resident-side event studies ----
# Where the live-and-work loss goes, year by year. Employed residents = live and
# work + residents who commute out. Each of the three is run in logs and as a
# count per employed resident the year before the event. In the second form the
# two pieces sum to the total at every event year.
# Outputs -> data/results/resident_side_es_coefs.csv, resident_side_es_att.csv,
#            figures/resident_side_es_log.png, resident_side_es_per_resident.png
if (RUN_RESIDENT_SIDE_ES) local({
  model_cols <- c("muni", "year", "stack", "stack_muni", "stack_year", FE_VARS, "treat_cell_muni",
                  "realized_dose_muni", "dose_stack", "rel", "cell_sd", "dose_sd", ctrls)
  log_outcomes <- c("log_live_and_work", "log_out_commuters", "log_total_residents")
  before_event <- as_tibble(es_stack) %>%
    filter(rel == -1) %>%
    select(stack, muni, residents_before = total_residents)
  resident_stack <- as_tibble(es_stack) %>%
    select(all_of(c(model_cols, log_outcomes, "live_and_work", "out_commuters", "total_residents"))) %>%
    left_join(before_event, by = c("stack", "muni")) %>%
    # the three per-resident outcomes share one sample so they sum: a town-year
    # missing a count is out, and so is a town with no count the year before its event
    mutate(counts_complete = !is.na(live_and_work) & !is.na(out_commuters) & !is.na(total_residents) &
             !is.na(residents_before) & residents_before > 0,
           live_work_per_resident   = if_else(counts_complete, live_and_work / residents_before, NA_real_),
           commute_out_per_resident = if_else(counts_complete, out_commuters / residents_before, NA_real_),
           residents_per_resident   = if_else(counts_complete, total_residents / residents_before, NA_real_))

  outcomes <- tribble(
    ~outcome,                   ~scale,                       ~piece,
    "log_live_and_work",        "Log",                        "Live and work",
    "log_out_commuters",        "Log",                        "Commute out",
    "log_total_residents",      "Log",                        "Employed residents",
    "live_work_per_resident",   "Per pre-event resident",     "Live and work",
    "commute_out_per_resident", "Per pre-event resident",     "Commute out",
    "residents_per_resident",   "Per pre-event resident",     "Employed residents")
  cells <- c("Inc-bind", "Inc-becomes", "Inc-nobind")

  fit_event_study <- function(outcome, cell_name) {
    model_data <- resident_stack %>%
      filter(treat_cell_muni %in% c("NC", cell_name)) %>%
      select(all_of(c(setdiff(model_cols, "stack"), outcome))) %>%
      filter(complete.cases(.))
    model <- feols(es_formula(outcome), data = model_data, cluster = ~muni)
    coefs <- event_coefs(model)
    wald <- wald_pretrend(model, "^rel::-[2-9]")
    list(coefs = coefs %>% mutate(outcome = outcome, cell = cell_name, n = nobs(model)),
         summary = tibble(outcome = outcome, cell = cell_name,
                          att_pre = mean(coefs$est[coefs$rel <= -2]),
                          att_post = mean(coefs$est[coefs$rel >= 0 & coefs$rel <= 5]),
                          att_post_se = mean_se(coefs$se[coefs$rel >= 0 & coefs$rel <= 5]),
                          est_at_5 = coefs$est[coefs$rel == 5], se_at_5 = coefs$se[coefs$rel == 5],
                          wald_pre_p = wald$p, n = nobs(model),
                          treated_towns = n_distinct(model_data$muni[model_data$treat_cell_muni == cell_name])))
  }
  grid <- expand.grid(outcome = outcomes$outcome, cell = cells, stringsAsFactors = FALSE)
  tasks <- lapply(seq_len(nrow(grid)), function(row) {
    outcome <- grid$outcome[row]; cell_name <- grid$cell[row]
    function() fit_event_study(outcome, cell_name)
  })
  fits <- par_tasks(tasks, label = "resident_side_es", max_workers = 3)
  coefs <- bind_rows(lapply(fits, `[[`, "coefs")) %>% left_join(outcomes, by = "outcome")
  es_summary <- bind_rows(lapply(fits, `[[`, "summary")) %>% left_join(outcomes, by = "outcome")
  fwrite(coefs, file.path(RESULTS_DIR, "resident_side_es_coefs.csv"))
  fwrite(es_summary, file.path(RESULTS_DIR, "resident_side_es_att.csv"))
  print(es_summary %>% select(scale, cell, piece, att_pre, att_post, att_post_se, est_at_5, se_at_5, wald_pre_p, n, treated_towns) %>%
          arrange(scale, match(cell, cells)) %>%
          mutate(across(where(is.double), ~ round(.x, 3))), n = Inf, width = Inf)

  # one figure per scale: a row per piece, a column per group, the year before the event set to zero
  reference_year <- distinct(coefs, outcome, scale, piece, cell) %>% mutate(rel = -1L, est = 0, se = 0)
  plot_rows <- bind_rows(coefs, reference_year) %>%
    mutate(piece = factor(piece, levels = unique(outcomes$piece)),
           group = factor(cell_name(cell), levels = cell_name(cells)))
  # the figures folder is shared across variants, so only the main model draws them
  if (MODEL_VARIANT == "main") for (scale_name in unique(outcomes$scale)) {
    figure <- ggplot(filter(plot_rows, scale == scale_name), aes(rel, est)) +
      geom_hline(yintercept = 0, color = "grey40", linewidth = 0.3) +
      geom_vline(xintercept = -0.5, color = "grey40", linetype = "dashed", linewidth = 0.3) +
      geom_errorbar(aes(ymin = est - 1.96 * se, ymax = est + 1.96 * se), width = 0.2, color = PAPER_RED) +
      geom_line(color = PAPER_RED) + geom_point(color = PAPER_RED, size = 1.5) +
      facet_grid(piece ~ group, scales = "free_y") +
      scale_x_continuous(breaks = -5:5) +
      labs(x = "Years since the first rate increase",
           y = if (scale_name == "Log") "Log points per point of rate" else "Workers per pre-event employed resident, per point of rate") +
      theme_paper()
    file_name <- if (scale_name == "Log") "resident_side_es_log.png" else "resident_side_es_per_resident.png"
    ggsave(file.path(OUT_DIR, file_name), figure, width = 9, height = 7, dpi = 300)
  }
  message("Saved data/results/resident_side_es_coefs.csv, resident_side_es_att.csv and figures/resident_side_es_*.png")
})

# Pooled realized-dose ES ----
# All increases together against the control towns.
if (RUN_POOLED_ES) local({
  inc_cells <- c("Inc-bind", "Inc-becomes", "Inc-nobind")
  dec_cells <- c("Dec-bind", "Dec-becomes-non", "Dec-nobind")
  outcomes <- c("log_live_and_work", "log_in_commuters", "log_total_jobs",
                "share_live_in", "share_work_outside")

  run_pooled_es <- function(direction) {
    pooled_cells <- if (direction == "Inc") inc_cells else dec_cells
    direction_data <- filter(es_stack, as.character(treat_cell_muni) %in% c(pooled_cells, "NC"))
    # dose_stack is kept only so rows the pooled regression drops are dropped here too
    coef_rows <- list()
    summary_rows <- list()
    for (outcome in outcomes) {
      model_data <- direction_data %>%
        select(all_of(c("muni", "year", "stack", "stack_muni", "stack_year", FE_VARS, "rel",
                        "realized_dose_muni", "dose_stack", "cell_sd", "dose_sd", outcome, ctrls))) %>%
        filter(complete.cases(.))
      if (nrow(model_data) == 0) next
      model <- tryCatch(feols(es_formula(outcome), data = model_data, cluster = ~muni),
                        error = function(e) NULL)
      if (is.null(model)) next
      coefs <- event_coefs(model)
      if (nrow(coefs) == 0) next
      coef_rows[[length(coef_rows) + 1L]] <- coefs %>%
        mutate(outcome = outcome, direction = direction, n = nobs(model))
      post <- filter(coefs, rel >= 0, rel <= 5)
      pre  <- filter(coefs, rel <= -2)
      wald <- wald_pretrend(model, "^rel::-[2-9]")
      dep_var <- model$fitted.values + model$residuals
      summary_rows[[length(summary_rows) + 1L]] <- tibble(
        outcome = outcome, direction = direction,
        att_post      = round(mean(post$est, na.rm = TRUE), 3),
        att_post_se   = round(mean_se(post$se), 3),
        att_pre       = round(mean(pre$est, na.rm = TRUE), 3),
        att_pre_se    = round(mean_se(pre$se), 3),
        wald_pre_stat = round(wald$stat, 3),
        wald_pre_df   = wald$df,
        wald_pre_p    = round(wald$p, 4),
        n             = nobs(model),
        r2            = round(fitstat(model, "r2", simplify = TRUE), 4),
        wr2           = round(fitstat(model, "wr2", simplify = TRUE), 4),
        dep_mean      = round(mean(dep_var, na.rm = TRUE), 3),
        dep_sd        = round(sd(dep_var, na.rm = TRUE), 3))
    }
    list(coefs = bind_rows(coef_rows), summary = bind_rows(summary_rows))
  }

  increases <- run_pooled_es("Inc")
  decreases <- run_pooled_es("Dec")   # empty: decrease munis are dropped in build_headline_env()
  fwrite(bind_rows(increases$coefs, decreases$coefs),
         file.path(RESULTS_DIR, "pooled_es_cousub_coefs.csv"))
  pooled_summary <- bind_rows(increases$summary, decreases$summary)
  fwrite(pooled_summary, file.path(RESULTS_DIR, "pooled_es_cousub_att.csv"))
  print(pooled_summary)
})

if (requireNamespace("beepr", quietly = TRUE)) beepr::beep()
