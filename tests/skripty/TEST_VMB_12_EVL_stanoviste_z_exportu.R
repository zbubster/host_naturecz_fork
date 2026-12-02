# Spustit z kořene repozitáře. Rodič měří RAM, výpočet běží v čistém procesu R.
if (base::Sys.getenv("HOST_TEST_STAGE") != "stanoviste") {
  base::local({
    base::source("tests/skripty/vmb_benchmark_helpers.R", local = TRUE)
    previous <- base::Sys.getenv("HOST_VMB_12_PREVIOUS_RUN",
      unset = "Outputs/Test/VMB_parallel/EVL12_771487db4e6f1")
    path <- base::file.path(previous, "workers_3")
    latest <- base::file.path(path, "paseky", "paseky_results_latest.csv")
    targets <- utils::read.csv(base::file.path(path, "targets.csv"), colClasses = "character")
    exported <- utils::read.csv2(latest, colClasses = "character")
    keys <- base::c("SITECODE", "HABITAT_CODE")
    base::stopifnot(base::nrow(targets) == 53L, base::length(base::unique(targets$SITECODE)) == 12L,
                    !base::anyDuplicated(targets[keys]), !base::anyDuplicated(exported[keys]),
                    base::nrow(exported) == base::nrow(targets),
                    base::nrow(dplyr::anti_join(targets, exported, by = keys)) == 0L)
    scenario <- base::list(workers = 3L, targets = targets[keys], paseky_file = latest)
    run_vmb_benchmark(base::list(scenario), "EVL12_stanoviste_z_exportu_",
                      stage_file = "tests/skripty/TEST_VMB_12_EVL_stanoviste_z_exportu.R")
  })
} else {
  out <- base::Sys.getenv("HOST_TEST_OUTPUT")
  targets <- utils::read.csv(base::file.path(out, "targets.csv"), colClasses = "character")
  keys <- base::c("SITECODE", "HABITAT_CODE")
  latest <- base::file.path(out, "paseky", "paseky_results_latest.csv")
  base::stopifnot(base::file.exists(latest), future::supportsMulticore())
  base::source("R/01_stanoviste/RUN_stanoviste.R")
  stanoviste_inputs <- load_stanoviste_inputs(
    repo_root = repo_root, paseky_file = latest, config_env = stanoviste_inputs$config_env,
    keep_config_env = TRUE, vmb_by_site = TRUE
  )
  base::options(future.globals.maxSize = 24 * 1024^3)
  # Zkontrolovat import identifikátorů ještě před spuštěním workerů.
  imported <- stanoviste_inputs$tables$paseky
  missing <- dplyr::anti_join(targets[keys], imported[keys], by = keys)
  if (base::nrow(missing)) {
    base::print(missing)
    base::stop("Po načtení exportu pasek chybí uvedené kombinace.")
  }
  pending <- targets[keys]
  checkpoint <- base::Sys.getenv("HOST_VMB_12_CHECKPOINT")
  if (base::nzchar(checkpoint)) {
    old <- base::file.path(checkpoint, "workers_3")
    old_targets <- utils::read.csv(base::file.path(old, "targets.csv"), colClasses = "character")
    old_latest <- base::file.path(old, "paseky", "paseky_results_latest.csv")
    base::stopifnot(base::file.exists(old_latest),
                    base::identical(base::unname(tools::md5sum(old_latest)),
                                    base::unname(tools::md5sum(latest))),
                    base::identical(old_targets[keys], targets[keys]))
    saved <- base::readRDS(base::file.path(old, "raw_success.rds"))
    old_log <- utils::read.csv(base::file.path(old, "batch_log.csv"), colClasses = "character")
    saved_log <- dplyr::filter(old_log, status == "ok")
    base::stopifnot(!base::anyDuplicated(saved[keys]), !base::anyDuplicated(old_log[keys]),
                    base::nrow(saved) == base::nrow(saved_log),
                    base::nrow(dplyr::anti_join(saved_log, saved, by = keys)) == 0L,
                    base::nrow(dplyr::anti_join(saved, targets, by = keys)) == 0L)
    pending <- dplyr::anti_join(targets[keys], saved[keys], by = keys)
  }
  base::message("Počet kombinací k dopočtu: ", base::nrow(pending))
  batch <- run_stanoviste_batch(pending, parallel = TRUE, workers = 3L,
                                parallel_plan = "multicore", stop_on_error = FALSE)
  if (base::nzchar(checkpoint)) {
    # Dávka přiděluje lokální ID od jedničky. Obnovit ID původního zadání.
    index <- dplyr::mutate(targets[keys], .target_id = dplyr::row_number())
    combine <- function(previous, current) {
      rows <- dplyr::bind_rows(dplyr::select(previous, -dplyr::any_of(".target_id")),
                               dplyr::select(current, -dplyr::any_of(".target_id")))
      dplyr::inner_join(index, rows, by = keys)
    }
    batch$results <- combine(saved, batch$results)
    batch$log <- combine(saved_log, batch$log)
  }
  # Uložit výsledky a přesné chyby ještě před hodnocením a exportem.
  utils::write.csv(batch$log, base::file.path(out, "batch_log.csv"), row.names = FALSE)
  base::saveRDS(batch$results, base::file.path(out, "raw_success.rds"))
  errors <- dplyr::filter(batch$log, status != "ok")
  utils::write.csv(errors, base::file.path(out, "failed_targets.csv"), row.names = FALSE)
  if (base::nrow(errors)) base::print(base::as.data.frame(errors), row.names = FALSE)
  ok <- dplyr::filter(batch$log, status == "ok")
  raw <- batch$results
  base::stopifnot(base::nrow(batch$log) == base::nrow(targets),
                  !base::anyDuplicated(batch$log[keys]),
                  base::nrow(dplyr::anti_join(targets, batch$log, by = keys)) == 0L,
                  base::nrow(raw) > 0L, base::nrow(raw) == base::nrow(ok),
                  !base::anyDuplicated(raw[keys]),
                  base::nrow(dplyr::anti_join(ok, raw, by = keys)) == 0L)
  p <- dplyr::left_join(raw[keys], stanoviste_inputs$tables$paseky, by = keys)
  for (metric in base::c("PASEKY_AREA_HA", "ROZLOHA_HOLINY", "POCET_SEGMENTU_PASEKY")) {
    src <- if (metric == "PASEKY_AREA_HA") "ROZLOHA_PASEKY" else metric
    base::stopifnot(metric %in% base::names(raw), src %in% base::names(p),
                    base::isTRUE(base::all.equal(raw[[metric]], p[[src]], tolerance = 1e-8)))
  }
  inputs <- stanoviste_hodnoceni_inputs
  evaluated <- stanoviste_hodnoceni(
    results = raw, limits = inputs$limits, minimisize = inputs$minimisize,
    site_context = inputs$site_context, sdo_ii_sites = inputs$sdo_ii_sites
  )
  base::stopifnot(base::nrow(evaluated) == base::nrow(raw),
                  !base::anyDuplicated(evaluated[keys]),
                  base::nrow(dplyr::anti_join(raw, evaluated, by = keys)) == 0L)
  folder <- if (base::nrow(errors)) "stanoviste_partial" else "stanoviste"
  stanoviste_export(
    raw_results = raw, evaluated_results = evaluated, final_results = evaluated,
    batch_log = batch$log, indicator_lookup = inputs$indicator_lookup,
    habitat_lookup = inputs$habitat_lookup, site_context = inputs$site_context,
    output_dir = base::file.path(out, folder), period_id = base::format(base::Sys.Date(), "%y"),
    assessment_year = base::as.integer(base::format(base::Sys.Date(), "%Y"))
  )
  if (base::nrow(errors)) base::stop("Neúplný běh. Podrobnosti viz workers_3/failed_targets.csv.")
}
