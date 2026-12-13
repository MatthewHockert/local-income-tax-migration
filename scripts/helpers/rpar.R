# rpar.R: a machine-wide, load-aware parallel runner for R model fits.
#
# Every R script that sources this file shares one set of slots on the machine (RPAR_DIR), so the cap RPAR_MAX counts
# every process doing work across all scripts at once: each script's main process holds a slot while it computes and
# gives it back while it waits for its workers; each worker holds a slot while it runs. A script never starts a worker
# unless a slot is free, RPAR_RESERVE cores stay free for the person using the laptop, and free memory stays above
# RPAR_MIN_FREE_GB. Workers are forked (they share the parent's data, no copy).
#
# Cleanup (no process outlives its work):
#   - a worker exits as soon as its task returns
#   - when a script ends, errors, or is interrupted, its running workers are killed and its slots released
#   - if a script is killed hard (kill -9, a crash), its workers finish their one task and exit; any process still
#     holding a slot whose script is gone is killed by the next rpar call on the machine, or by rpar_sweep()
#   - rpar_status() lists what holds each slot
#
# Use:  source("rpar.R")  then  par_tasks(list(a = function() ..., b = function() ...))   (results in order)
#       par_submit(tasks) / par_collect(handle) to queue long tasks in the background
#       pfit_tasks(rhs, data, fes, outcomes, cluster) builds one fixest fit per outcome; lean_fit() strips returned fits
# Fit cache: every task built with cached_task() or pfit_tasks() is saved under a fingerprint of what determines its
# result (formula, fixed effects, clusters, weights, the data columns it uses, the package version). A rerun loads
# any task whose fingerprint is unchanged and fits only what is new, so changing one model never refits the others.
# Settings (environment variables): RPAR_MAX (default 5), RPAR_RESERVE (1), RPAR_MIN_FREE_GB (6), RPAR_DIR,
# RPAR_CACHE (folder, default "fit_cache" in the working directory; "off" disables), RPAR_CACHE_SALT (change it to
# force every fit to rerun). RPAR_MAX=1 runs everything serially in the main process (for checking results).

`%||%` <- function(a, b) if (is.null(a)) b else a
RPAR_MAX         <- as.integer(Sys.getenv("RPAR_MAX", "5"))
RPAR_RESERVE     <- as.numeric(Sys.getenv("RPAR_RESERVE", "1"))
RPAR_MIN_FREE_GB <- as.numeric(Sys.getenv("RPAR_MIN_FREE_GB", "6"))
RPAR_BG_MAX      <- as.integer(Sys.getenv("RPAR_BG_MAX", "2"))   # background workers while foreground work waits
RPAR_DIR         <- Sys.getenv("RPAR_DIR", file.path(path.expand("~"), ".rpar", "slots"))
dir.create(RPAR_DIR, recursive = TRUE, showWarnings = FALSE)

# Slots ----
# A slot is a directory RPAR_DIR/slot_<i>; dir.create() is atomic, so two processes cannot take the same slot. The
# file "owner" inside says which script (parent pid) and which process (pid) hold it.
pid_alive <- function(pid) !is.na(pid) && isTRUE(tools::pskill(pid, 0L))
slot_owner <- function(path) {
  f <- file.path(path, "owner")
  if (!file.exists(f)) return(NULL)
  x <- tryCatch(strsplit(readLines(f, warn = FALSE)[1], " ")[[1]], error = function(e) NULL)
  if (length(x) < 3) return(NULL)
  suppressWarnings(list(parent = as.integer(x[1]), pid = as.integer(x[2]), role = x[3]))
}
slot_write <- function(path, parent, pid, role) writeLines(paste(parent, pid, role, format(Sys.time(), "%H:%M:%S")), file.path(path, "owner"))
slot_paths <- function() file.path(RPAR_DIR, paste0("slot_", seq_len(RPAR_MAX)))
# reclaim slots whose script is gone; kill any process still running for a dead script (an orphan)
rpar_sweep <- function(verbose = FALSE) {
  for (p in slot_paths()[dir.exists(slot_paths())]) {
    o <- slot_owner(p)
    if (is.null(o)) {                                         # half-written: reclaim if older than a minute
      if (difftime(Sys.time(), file.mtime(p), units = "secs") > 60) unlink(p, recursive = TRUE)
      next
    }
    if (!pid_alive(o$parent)) {
      if (o$pid != o$parent && pid_alive(o$pid)) {
        kill_tree(o$pid)
        if (verbose) message("rpar: killed orphan ", o$pid, " (its script ", o$parent, " is gone)")
      }
      unlink(p, recursive = TRUE)
    } else if (!pid_alive(o$pid)) unlink(p, recursive = TRUE) # worker gone, slot left behind
  }
  invisible()
}
slot_try <- function(pid, role) {
  rpar_sweep()
  # until a worker exists, the slot names the script itself, so no other script's sweep can take it back mid-launch
  for (p in slot_paths()) if (dir.create(p, showWarnings = FALSE)) { slot_write(p, Sys.getpid(), if (is.na(pid)) Sys.getpid() else pid, role); return(p) }
  NULL
}
slot_wait <- function(role) {                                 # blocking: the main process's own slot
  repeat { p <- slot_try(Sys.getpid(), role); if (!is.null(p)) return(p); Sys.sleep(2) }
}
slot_release <- function(p) if (!is.null(p)) unlink(p, recursive = TRUE)
rpar_status <- function() {
  p <- slot_paths()
  data.frame(slot = basename(p), taken = dir.exists(p),
             owner = vapply(p, function(x) if (dir.exists(x) && file.exists(file.path(x, "owner")))
               readLines(file.path(x, "owner"), warn = FALSE)[1] else "", ""), row.names = NULL)
}

# Machine load ----
rpar_pids <- function() unique(unlist(lapply(slot_paths()[dir.exists(slot_paths())], function(p) { o <- slot_owner(p); c(o$parent, o$pid) })))
cores_used_by_others <- function() {
  ps <- read.table(text = system("ps -A -o pid=,pcpu=", intern = TRUE), col.names = c("pid", "pcpu"))
  sum(ps$pcpu[!ps$pid %in% c(Sys.getpid(), rpar_pids())]) / 100
}
free_mem_gb <- function() {
  if (Sys.info()[["sysname"]] == "Darwin") {
    vm <- system("vm_stat", intern = TRUE)
    page <- as.numeric(sub(".*page size of ([0-9]+) bytes.*", "\\1", vm[1]))
    pages <- function(k) as.numeric(gsub("[^0-9]", "", sub(".*:", "", vm[grepl(k, vm, fixed = TRUE)][1])))
    return((pages("Pages free") + pages("Pages inactive") + pages("Pages speculative")) * page / 1e9)
  }
  mi <- readLines("/proc/meminfo")
  as.numeric(gsub("[^0-9]", "", mi[grepl("^MemAvailable", mi)])) / 1e6
}
load_allows <- function(n_running) {                          # room for one more worker, by CPU and memory
  free_cores <- parallel::detectCores() - cores_used_by_others() - RPAR_RESERVE
  n_running < max(1, floor(free_cores)) && (n_running == 0 || free_mem_gb() > RPAR_MIN_FREE_GB)
}

# Fit cache ----
# A task carries attr "cache_key". par_tasks() loads a cached result in the main process (no worker, no slot) and
# saves each new result after its worker returns. Files are written to a temporary name and renamed, so two scripts
# never read a half-written file. What goes into a key is the caller's promise that nothing else changes the result:
# pfit_tasks() uses the formula, fixed effects, cluster and weights, the hash of every data column they name, and the
# fixest version; cached_task() takes any list of key parts (include every value the task closes over).
RPAR_CACHE      <- Sys.getenv("RPAR_CACHE", "fit_cache")
RPAR_CACHE_SALT <- Sys.getenv("RPAR_CACHE_SALT", "")
cache_on <- function() !identical(RPAR_CACHE, "off") && requireNamespace("digest", quietly = TRUE)
if (cache_on()) dir.create(RPAR_CACHE, recursive = TRUE, showWarnings = FALSE)
cache_key <- function(parts) digest::digest(c(list(salt = RPAR_CACHE_SALT, r = R.version$minor), parts), algo = "xxhash64")
cache_file <- function(key) file.path(RPAR_CACHE, paste0(key, ".rds"))
cached_task <- function(f, key_parts) { if (cache_on()) attr(f, "cache_key") <- cache_key(key_parts); f }
cache_get <- function(f) {                                   # an empty (NULL) file is a miss, never a result
  k <- attr(f, "cache_key"); if (is.null(k) || !file.exists(cache_file(k))) return(NULL)
  v <- readRDS(cache_file(k)); if (is.null(v)) { unlink(cache_file(k)); return(NULL) }
  list(v)
}
cache_put <- function(f, value) {
  k <- attr(f, "cache_key"); if (is.null(k) || is.null(value)) return(invisible())   # never cache an empty result
  tmp <- tempfile(tmpdir = RPAR_CACHE, fileext = ".tmp"); saveRDS(value, tmp); file.rename(tmp, cache_file(k))
}
rpar_cache_clear <- function() unlink(list.files(RPAR_CACHE, "\\.rds$", full.names = TRUE))
# hash of the data columns a model uses (every value, so any change to the data a fit uses changes its key)
data_hash <- function(data, vars) digest::digest(data[sort(intersect(vars, names(data)))], algo = "xxhash64")

# The pool ----
POOL <- new.env()
POOL$queue <- list(); POOL$running <- list(); POOL$done <- list(); POOL$id <- 0L
# the main process takes a slot while it computes (not the pipeline runner, which only waits: options(rpar.no_main = TRUE))
POOL$main_slot <- if (RPAR_MAX > 1 && !isTRUE(getOption("rpar.no_main"))) slot_wait("main") else NULL
descendants <- function(pid) {                               # every process below pid
  kids <- suppressWarnings(as.integer(system(paste("pgrep -P", pid), intern = TRUE)))
  kids <- kids[!is.na(kids)]
  c(kids, unlist(lapply(kids, descendants)))
}
kill_tree <- function(pid, signal = tools::SIGTERM) {         # a process and everything it started
  for (p in rev(c(pid, descendants(pid)))) tools::pskill(p, signal)
}
pool_kill <- function() {
  for (r in POOL$running) { kill_tree(r$job$pid); slot_release(r$slot) }
  if (length(POOL$running)) try(parallel::mccollect(lapply(POOL$running, `[[`, "job"), wait = FALSE), silent = TRUE)
  POOL$running <- list(); POOL$queue <- list()
}
rpar_exit <- function(e) { pool_kill(); slot_release(POOL$main_slot); POOL$main_slot <- NULL }
reg.finalizer(POOL, rpar_exit, onexit = TRUE)                 # no worker or slot outlives the script
pool_add <- function(tasks, bg) {
  ids <- character(0)
  for (f in tasks) {
    POOL$id <- POOL$id + 1L; id <- as.character(POOL$id); ids <- c(ids, id)
    hit <- if (cache_on()) cache_get(f) else NULL
    if (!is.null(hit)) { POOL$done[[id]] <- hit; POOL$hits <- (POOL$hits %||% 0L) + 1L; next }   # from the cache: no worker
    POOL$queue[[id]] <- list(f = f, bg = bg)
  }
  ids
}
pool_pump <- function() {
  while (length(POOL$queue) && load_allows(length(POOL$running)) && length(POOL$running) < (POOL$cap %||% Inf)) {
    q_bg <- vapply(POOL$queue, `[[`, TRUE, "bg"); r_bg <- vapply(POOL$running, `[[`, TRUE, "bg")
    fg_busy <- any(!q_bg) || any(!r_bg)
    id <- if (any(!q_bg)) names(POOL$queue)[!q_bg][1] else
      if (sum(r_bg) < (if (fg_busy) RPAR_BG_MAX else RPAR_MAX)) names(POOL$queue)[1] else break
    slot <- slot_try(NA_integer_, "worker")
    if (is.null(slot)) break                                  # every slot on the machine is busy
    t <- POOL$queue[[id]]; POOL$queue[[id]] <- NULL
    job <- parallel::mcparallel(t$f(), silent = FALSE)
    slot_write(slot, Sys.getpid(), job$pid, "worker")
    POOL$running[[as.character(job$pid)]] <- list(job = job, id = id, bg = t$bg, slot = slot, f = t$f)
  }
  POOL$peak <- max(POOL$peak %||% 0L, length(POOL$running))
  if (!length(POOL$running)) return(invisible())
  done <- parallel::mccollect(lapply(POOL$running, `[[`, "job"), wait = FALSE, timeout = 0.5)
  for (pid in names(done)) {
    r <- done[[pid]]; run <- POOL$running[[pid]]
    slot_release(run$slot); POOL$running[[pid]] <- NULL
    # a worker that died (killed for memory, crashed) returns nothing: stop with a clear message, never a silent NULL
    if (is.null(r)) { pool_kill(); stop("rpar worker task ", run$id, " died without a result (out of memory?). ",
                                          "Rerun with fewer workers: par_tasks(..., max_workers = 2) or RPAR_MAX.", call. = FALSE) }
    if (inherits(r, "try-error")) { pool_kill(); stop("rpar worker task ", run$id, ": ", r) }
    cache_put(run$f, r)
    POOL$done[[run$id]] <- list(r)
  }
}
pool_wait <- function(ids) {
  slot_release(POOL$main_slot); POOL$main_slot <- NULL        # the main process waits, so its slot goes to a worker
  on.exit(if (is.null(POOL$main_slot) && !isTRUE(getOption("rpar.no_main"))) POOL$main_slot <- slot_wait("main"))
  while (!all(ids %in% names(POOL$done))) pool_pump()
  out <- lapply(ids, function(i) POOL$done[[i]][[1]])
  POOL$done[ids] <- NULL
  out
}
RPAR_LOG <- new.env(); RPAR_LOG$rows <- list()
par_log_row <- function(label, n, t0, bg) {
  secs <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  RPAR_LOG$rows[[length(RPAR_LOG$rows) + 1]] <- data.frame(label = label, tasks = n, background = bg, peak_workers = POOL$peak %||% 1L, seconds = secs)
  message(sprintf("[rpar] %s%s: %d tasks (%d from cache), up to %d workers, %.0f s", if (bg) "background " else "", label, n,
                  POOL$hits %||% 0L, POOL$peak %||% 0L, secs))
  POOL$peak <- NULL; POOL$hits <- NULL
}
# max_workers caps this batch's workers below the machine-wide cap, for memory-heavy tasks. serial = TRUE runs the
# batch one task at a time in the main process (still cached), for tasks that each need several GB: a forked worker
# that allocates that much is killed by the OS even when the machine has memory free (Nov 12: wild bootstraps).
par_tasks <- function(tasks, label = "", max_workers = NULL, serial = FALSE) {
  if (!length(tasks)) return(list())
  if (RPAR_MAX <= 1 || serial) {
    t0 <- Sys.time(); POOL$hits <- NULL
    res <- setNames(lapply(tasks, run_serial), names(tasks))
    if (serial && RPAR_MAX > 1) { POOL$peak <- 0L; par_log_row(paste(label, "(serial)"), length(tasks), t0, FALSE) }
    return(res)
  }
  t0 <- Sys.time()
  POOL$cap <- max_workers; on.exit(POOL$cap <- NULL, add = TRUE)
  POOL$hits <- NULL; POOL$peak <- NULL                         # this batch's counts only
  res <- pool_wait(pool_add(tasks, bg = FALSE))
  par_log_row(label, length(tasks), t0, FALSE)
  setNames(res, names(tasks))
}
run_serial <- function(f) {                                   # RPAR_MAX=1 or serial = TRUE: same cache, no workers
  hit <- if (cache_on()) cache_get(f) else NULL
  if (!is.null(hit)) { POOL$hits <- (POOL$hits %||% 0L) + 1L; return(hit[[1]]) }
  r <- f(); cache_put(f, r); r
}
par_submit <- function(tasks, label = "") {
  force(tasks)
  if (RPAR_MAX <= 1) return(list(now = setNames(lapply(tasks, run_serial), names(tasks)), label = label))
  h <- list(ids = pool_add(tasks, bg = TRUE), names = names(tasks), label = label, t0 = Sys.time())
  pool_pump()
  h
}
par_collect <- function(h) {
  if (!is.null(h$now)) return(h$now)
  res <- pool_wait(h$ids)
  par_log_row(h$label, length(h$ids), h$t0, TRUE)
  setNames(res, h$names)
}

# fixest helpers ----
# A returned fit keeps coefficients, clustered vcov, sample and fit statistics; it drops the per-row parts, which
# cuts a large fit from tens of MB to under 1 MB. A lean fit cannot give residuals, predictions, fixed effects or a
# new vcov: compute those inside the task.
LEAN_DROP <- c("residuals", "fitted.values", "scores", "sumFE", "fixef_id", "slope_variables_reordered", "hessian")
lean_fit <- function(m) {
  for (k in intersect(LEAN_DROP, names(m))) m[[k]] <- NULL
  m$call_env <- globalenv()
  if (!is.null(m$fml)) environment(m$fml) <- globalenv()
  m
}
pfit_tasks <- function(rhs, data, fes, outcomes, cluster, weights = NULL) {
  setNames(lapply(outcomes, function(y) {
    force(y)
    fml <- paste(y, "~", rhs, "|", fes)
    vars <- c(all.vars(as.formula(fml)), all.vars(cluster), if (!is.null(weights)) all.vars(weights))
    f <- function() lean_fit(fixest::feols(as.formula(fml), data, cluster = cluster, weights = weights))
    if (!cache_on()) return(f)
    cached_task(f, list("feols", fml, deparse(cluster), if (is.null(weights)) "" else deparse(weights),
                        data_hash(data, vars), as.character(utils::packageVersion("fixest"))))
  }), outcomes)
}
pfit_outcomes <- function(rhs, data, fes, outcomes, cluster, weights = NULL, label = rhs) {
  par_tasks(pfit_tasks(rhs, data, fes, outcomes, cluster, weights), label = label)
}
