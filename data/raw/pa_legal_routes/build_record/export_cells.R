suppressMessages({library(data.table); library(dplyr)})
source(here::here("scripts","helpers","helpers.R"))
env <- build_headline_env(); ctrls <- env$ctrls
md <- as.data.table(env$stk_muni) %>%
  select(any_of(c("muni","year","treat_cell","dose_stack","cell_sd","dose_sd","stack_muni","stack_year",FE_VARS,"log_live_and_work",ctrls))) %>%
  mutate(dose_sd = coalesce(dose_sd, 0)) %>% filter(complete.cases(.)) %>% as.data.table()
town <- md[, .(cell = { t <- setdiff(unique(as.character(treat_cell)), "NC"); if (length(t)) paste(sort(t), collapse = "+") else "Control" }), by = muni]
# first-change (event) year for treated towns
ev <- as.data.table(env$stk_muni)[treat_cell != "NC", .(event_year = min(stack)), by = muni]
town <- merge(town, ev, by = "muni", all.x = TRUE)
# the Python scripts read these two exports from ../map relative to where they run
out_dir <- Sys.getenv("ROUTE_BUILD_DIR", "map")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
fwrite(town, file.path(out_dir, "town_cells.csv"))
rp <- as.data.table(readRDS(file.path(DERIVED_DIR, "pa_rate_panel.rds")))[year >= 2001,
  .(municipality_id, cousub_fips, municipality, county, year, resident_eit, sd_eit, total_eit, muni_nonres_eit, nonres_imputed)]
fwrite(rp, file.path(out_dir, "rate_panel.csv"))
cat(nrow(town), nrow(rp), rp[, .N, by = .(municipality_id, year)][N > 1, .N], "\n")
