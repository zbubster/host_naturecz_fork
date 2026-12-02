# Spustit pomocí base::source() z kořene repozitáře.
base::local({
  base::source("tests/skripty/vmb_benchmark_helpers.R", local = TRUE)
  previous <- base::Sys.getenv("HOST_VMB_PREVIOUS_RUN",
    unset = "Outputs/Test/VMB_parallel/run_R_9690a607d5c80")
  scenarios <- base::lapply(2:3, function(workers) {
    path <- base::file.path(previous, base::paste0("workers_", workers))
    latest <- base::file.path(path, "paseky", "paseky_results_latest.csv")
    targets <- utils::read.csv(base::file.path(path, "targets.csv"), colClasses = "character")
    exported <- utils::read.csv2(latest, colClasses = "character")
    keys <- base::c("SITECODE", "HABITAT_CODE")
    base::stopifnot(!base::anyDuplicated(targets[keys]), !base::anyDuplicated(exported[keys]),
                    base::nrow(targets) == base::nrow(exported),
                    base::nrow(dplyr::anti_join(targets, exported, by = keys)) == 0L)
    base::list(workers = workers, targets = targets[keys], paseky_file = latest)
  })
  run_vmb_benchmark(scenarios, "stanoviste_z_exportu_")
})
