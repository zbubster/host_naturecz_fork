# Interní fáze testu. Spouští ji TEST_VMB_parallel.py v samostatném procesu R.
stage <- base::Sys.getenv("HOST_TEST_STAGE")
workers <- base::as.integer(base::Sys.getenv("HOST_TEST_WORKERS"))
out <- base::Sys.getenv("HOST_TEST_OUTPUT")
targets <- utils::read.csv(base::file.path(out, "targets.csv"), colClasses = "character")
base::stopifnot(base::length(base::unique(targets$SITECODE)) >= workers,
                future::supportsMulticore())
keys <- base::c("SITECODE", "HABITAT_CODE")

check_rows <- function(x) {
  base::stopifnot(base::all(keys %in% base::names(x)), !base::anyDuplicated(x[keys]),
                  base::nrow(x) == base::nrow(targets),
                  base::nrow(dplyr::anti_join(targets, x, by = keys)) == 0L)
}

if (stage == "paseky") {
  base::source("R/01_stanoviste/RUN_paseky.R")
  result <- run_paseky_workflow(
    targets = targets, parallel = TRUE, workers = workers, parallel_plan = "multicore",
    output_dir = base::file.path(out, "paseky"), write_results = TRUE
  )
  check_rows(result$result)
  check_rows(result$log)
  base::stopifnot(base::all(result$log$status == "ok"))
} else if (stage == "stanoviste") {
  latest <- base::file.path(out, "paseky", "paseky_results_latest.csv")
  base::stopifnot(base::file.exists(latest))
  base::source("R/01_stanoviste/RUN_stanoviste.R")
  stanoviste_inputs <- load_stanoviste_inputs(
    repo_root = repo_root, paseky_file = latest, config_env = stanoviste_inputs$config_env,
    keep_config_env = TRUE, vmb_by_site = TRUE
  )
  # Lokální limit pouze pro tento test s forkem. Minulý odhad future byl 12,68 GiB.
  # V logu ponecháme rozpad velikostí tabulek pro následnou optimalizaci.
  base::options(future.globals.maxSize = 24 * 1024^3)
  base::message("Velikosti vstupních tabulek [MiB]:")
  base::print(base::sort(base::vapply(stanoviste_inputs$tables, function(x) {
    base::as.numeric(utils::object.size(x)) / 1024^2
  }, base::numeric(1)), decreasing = TRUE))
  result <- run_stanoviste_workflow(
    targets = targets, parallel = TRUE, workers = workers, parallel_plan = "multicore",
    output_dir = base::file.path(out, "stanoviste"), write_results = TRUE,
    calculate_trend = FALSE
  )
  check_rows(result$batch_log)
  check_rows(result$result)
  check_rows(result$raw)
  p <- stanoviste_inputs$tables$paseky
  check_rows(p)
  joined <- dplyr::left_join(result$raw[keys], p, by = keys)
  base::stopifnot(base::all(result$batch_log$status == "ok"),
                  "CELKOVE_HODNOCENI_TOLER" %in% base::names(result$result))
  for (metric in base::c("PASEKY_AREA_HA", "ROZLOHA_HOLINY", "POCET_SEGMENTU_PASEKY")) {
    src <- if (metric == "PASEKY_AREA_HA") "ROZLOHA_PASEKY" else metric
    base::stopifnot(metric %in% base::names(result$raw), src %in% base::names(joined),
                    base::isTRUE(base::all.equal(result$raw[[metric]], joined[[src]],
                                                tolerance = 1e-8)))
  }
} else {
  base::stop("Neznámá fáze: ", stage)
}
