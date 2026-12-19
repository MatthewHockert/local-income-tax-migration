# run_pipeline.R: run any chunks of the analysis, or all of them, as soon as their inputs are ready.
#
#   Rscript run_pipeline.R all                    every chunk marked in_all, in dependency order, as many at once as allowed
#   Rscript run_pipeline.R 07:city 06:weighted    only these chunks (and nothing they depend on unless named)
#   Rscript run_pipeline.R --deps 07:city         these chunks plus everything upstream of them
#   Rscript run_pipeline.R --list                 the chunk table
#
# Each chunk is one script run with SECTIONS=<sections>. Chunks run as separate R processes; every model fit inside
# them goes through rpar.R, so the machine-wide cap (RPAR_MAX) holds across all chunks at once: cores a finished chunk
# frees go straight to the next chunk's fits. Two chunks of the same script never run at the same time (they write
# the same output files). A failed chunk stops everything downstream of it; the rest keep going. Logs: logs/<chunk>.log.
# When the runner ends or is interrupted, every chunk it started is stopped and rpar_sweep() frees their slots.

# The chunk table ----
# chunk: name used on the command line; script: an .R file (run with Rscript and SECTIONS=<sections>) or a .py file;
# sections: SECTIONS value ("all" = whole script); needs: chunks whose outputs it reads; in_all: part of "all";
# variant: MODEL_VARIANT for the run (see scripts/helpers/config.R). Each variant writes to its own results folder,
# so the same script can run for two variants at once.
M  <- "scripts/3_models/1_main_models.R"
ES <- "scripts/3_models/2_event_studies.R"
RB <- "scripts/3_models/3_robustness.R"
variant_chunks <- function(v) data.frame(
  chunk    = paste0(c("models:", "es:", "battery:"), v),
  script   = c(M, ES, RB),
  sections = c("headline,pooled", "all", "battery"),
  needs    = "", in_all = TRUE, args = "", variant = v, stringsAsFactors = FALSE)
CHUNKS <- rbind(
  data.frame(
    chunk    = c("models",  "es", "robustness", "figures",                       "tables"),
    script   = c(M,         ES,   RB,           "scripts/4_output/1_figures.R",  "scripts/4_output/2_tables.R"),
    sections = c("all",     "all", "all",       "all",                           "all"),
    needs    = c("",        "",   "",           "models, es, robustness, dcdh",  "models, es, robustness, dcdh, figures, models:r1_filled, models:r2_noslopes, models:r3_balanced, es:r1_filled, es:r2_noslopes, es:r3_balanced, battery:r1_filled, battery:r2_noslopes, battery:r3_balanced"),
    in_all   = TRUE, args = "", variant = "main", stringsAsFactors = FALSE),
  variant_chunks("r1_filled"), variant_chunks("r2_noslopes"), variant_chunks("r3_balanced"),
  transform(variant_chunks("filled_noslopes")[1, ], in_all = FALSE),   # reproduces the earlier headline: a refactor check
  data.frame(chunk = "dcdh", script = RB, sections = "dcdh_pooled,dcdh_bycell", needs = "",   # ~35 min, run on request
             in_all = FALSE, args = "", variant = "main", stringsAsFactors = FALSE))
MAX_CHUNKS <- as.integer(Sys.getenv("RUN_MAX_CHUNKS", "5"))  # chunk processes at once; the fits share RPAR_MAX slots

# Arguments ----
args <- commandArgs(trailingOnly = TRUE)
if ("--list" %in% args || !length(args)) { print(CHUNKS, row.names = FALSE); quit(save = "no") }
with_deps <- "--deps" %in% args
want <- setdiff(args, "--deps")
if (identical(want, "all")) want <- CHUNKS$chunk[CHUNKS$in_all]
bad <- setdiff(want, CHUNKS$chunk)
if (length(bad)) stop("unknown chunks: ", paste(bad, collapse = ", "), " (Rscript run_pipeline.R --list)")
needs_of <- function(ch) { n <- CHUNKS$needs[CHUNKS$chunk == ch]; if (n == "") character(0) else strsplit(n, ",\\s*")[[1]] }
if (with_deps) repeat { up <- setdiff(unlist(lapply(want, needs_of)), want); if (!length(up)) break; want <- c(up, want) }
todo <- CHUNKS[CHUNKS$chunk %in% want, ]

# Run ----
RPAR_FILE <- Sys.getenv("RPAR_FILE", "scripts/helpers/rpar.R")                 # where the project keeps rpar.R
options(rpar.no_main = TRUE)                                  # the runner only waits: it holds no work slot
source(RPAR_FILE)
dir.create("logs", showWarnings = FALSE)
state <- setNames(rep("waiting", nrow(todo)), todo$chunk)     # waiting, running, done, failed, skipped
jobs <- list(); started <- list(); took <- list()
stop_all <- function() {
  for (ch in names(jobs)) kill_tree(jobs[[ch]]$pid)           # the chunk, its R process, and its workers
  rpar_sweep()
}
on.exit(stop_all(), add = TRUE)
ready <- function(ch) {
  up <- intersect(needs_of(ch), todo$chunk)                   # needs outside the run are taken as already built
  all(state[up] == "done")
}
repeat {
  for (ch in names(state)[state == "waiting"]) {                # downstream of a failure: skip
    if (any(state[intersect(needs_of(ch), todo$chunk)] %in% c("failed", "skipped"))) { state[ch] <- "skipped"; message("skip ", ch) }
  }
  run_key <- paste(todo$script, todo$variant)                 # one chunk per script and variant at a time
  busy_scripts <- run_key[todo$chunk %in% names(state)[state == "running"]]
  for (ch in names(state)[state == "waiting"]) {
    row <- todo[todo$chunk == ch, ]
    if (sum(state == "running") >= MAX_CHUNKS || paste(row$script, row$variant) %in% busy_scripts || !ready(ch)) next
    log <- file.path("logs", paste0(gsub(":", "_", ch), ".log"))
    jobs[[ch]] <- parallel::mcparallel(if (grepl("[.]py$", row$script))
      system2("python3", c(row$script, strsplit(row$args, " ")[[1]]), stdout = log, stderr = log) else
      system2("Rscript", row$script, stdout = log, stderr = log,
              env = c(paste0("SECTIONS=", row$sections), paste0("MODEL_VARIANT=", row$variant))), silent = TRUE)
    state[ch] <- "running"; started[[ch]] <- Sys.time(); busy_scripts <- c(busy_scripts, paste(row$script, row$variant))
    message(format(Sys.time(), "%H:%M:%S"), " start ", ch, "  (", row$script, ", SECTIONS=", row$sections, ", variant=", row$variant, ")")
  }
  if (!any(state %in% c("waiting", "running"))) break
  if (!any(state == "running")) { message("nothing can start: check needs"); break }
  res <- parallel::mccollect(jobs[names(state)[state == "running"]], wait = FALSE, timeout = 5)
  for (pid in names(res)) {
    ch <- names(jobs)[vapply(jobs, function(j) as.character(j$pid) == pid, TRUE)]
    code <- res[[pid]]
    state[ch] <- if (identical(code, 0L)) "done" else "failed"
    took[[ch]] <- round(as.numeric(difftime(Sys.time(), started[[ch]], units = "mins")), 1)
    jobs[[ch]] <- NULL
    message(format(Sys.time(), "%H:%M:%S"), " ", state[ch], " ", ch, " (", took[[ch]], " min)",
            if (state[ch] == "failed") paste0(": see logs/", gsub(":", "_", ch), ".log") else "")
  }
}
print(data.frame(chunk = names(state), state = unname(state),
                 minutes = vapply(names(state), function(ch) took[[ch]] %||% NA_real_, 0)), row.names = FALSE)
rpar_sweep(verbose = TRUE)
quit(save = "no", status = as.integer(any(state %in% c("failed", "skipped"))))
