# Spusťte z kořene repozitáře na linuxovém výpočetním uzlu MetaCentra:
# base::source("tests/skripty/TEST_VMB_parallel.R")
base::local({
  stage_file <- "tests/skripty/TEST_VMB_parallel_stage.R"
  base::stopifnot(base::file.exists(stage_file),
                  base::file.access("/proc/self/smaps_rollup", 4L) == 0L)
  for (pkg in base::c("processx", "ps", "parallelly")) {
    if (!base::requireNamespace(pkg, quietly = TRUE)) base::stop("Chybí R balíček ", pkg)
  }
  cpus <- parallel::mcaffinity()
  if (base::length(cpus) < 3L || parallelly::availableCores() < 3L) {
    base::stop("Test potřebuje alokaci alespoň tří CPU.")
  }

  # Stanovištní předměty ochrany z listu Předmětolokality (únor 2025).
  sites <- base::list(
    CZ0414127 = base::c("3150", "5130", "6210", "6230", "6430", "6510", "8230", "8310", "9130", "9180", "40A0", "91E0", "91I0"),
    CZ0520178 = base::c("6510", "9110", "9130", "91E0"),
    CZ0530033 = base::c("6210", "6510", "9110", "9130")
  )
  parent <- "Outputs/Test/VMB_parallel"
  base::dir.create(parent, recursive = TRUE, showWarnings = FALSE)
  root <- base::tempfile("run_R_", tmpdir = base::normalizePath(parent))
  base::stopifnot(base::dir.create(root))
  summary_file <- base::file.path(root, "ram_summary.csv")
  base::message("Výstupy testu: ", root)

  # PSS vrátí poměrnou část sdílených stránek v KiB. Ukončené workery přeskočíme.
  read_pss <- function(handle) {
    path <- base::sprintf("/proc/%d/smaps_rollup", ps::ps_pid(handle))
    lines <- base::tryCatch(
      base::suppressWarnings(base::readLines(path, warn = FALSE)),
      error = function(e) base::character()
    )
    line <- base::grep("^Pss:", lines, value = TRUE)
    if (!base::length(line)) {
      if (!ps::ps_is_running(handle) || ps::ps_status(handle) == "zombie") return(NA_real_)
      base::stop("Nelze načíst PSS z ", path)
    }
    base::as.numeric(base::sub("^Pss:[[:space:]]*([0-9]+).*", "\\1", line))
  }

  measure <- function(stage, workers, out) {
    # Každá fáze běží v čistém neinteraktivním R. Fork probíhá až v tomto procesu.
    expr <- base::sprintf(
      "parallel::mcaffinity(c(%s)); base::source('%s')",
      base::paste(cpus[base::seq_len(workers)], collapse = ","), stage_file
    )
    log <- base::file.path(out, base::paste0(stage, ".log"))
    started <- base::proc.time()[["elapsed"]]
    job <- processx::process$new(
      base::file.path(base::R.home("bin"), "Rscript"), base::c("--vanilla", "-e", expr),
      env = base::c("current", HOST_TEST_STAGE = stage, HOST_TEST_WORKERS = base::as.character(workers),
                    HOST_TEST_OUTPUT = out, R_LIBS = base::paste(base::.libPaths(), collapse = ":"),
                    R_PARALLELLY_FORK_ENABLE = "true", OMP_NUM_THREADS = "1",
                    OPENBLAS_NUM_THREADS = "1", MKL_NUM_THREADS = "1"),
      stdout = log, stderr = "2>&1", cleanup_tree = TRUE
    )
    base::on.exit(job$kill_tree(), add = TRUE)
    leader <- ps::ps_handle(job$get_pid())
    peak <- 0
    samples <- max_processes <- 0L
    while (job$is_alive()) {
      sample <- base::tryCatch({
        handles <- base::c(base::list(leader), ps::ps_children(leader, recursive = TRUE))
        base::vapply(handles, read_pss, base::numeric(1))
      }, no_such_process = function(e) base::numeric())
      sample <- sample[!base::is.na(sample)]
      if (base::length(sample)) {
        peak <- base::max(peak, base::sum(sample))
        max_processes <- base::max(max_processes, base::length(sample))
        samples <- samples + 1L
      }
      base::Sys.sleep(0.25)
    }
    base::data.frame(
      exit_code = job$get_exit_status(), seconds = base::proc.time()[["elapsed"]] - started,
      peak_pss_gib = if (samples > 0L) peak / 1024^2 else NA_real_,
      samples = samples, max_processes = max_processes
    )
  }

  summary <- NULL
  failed <- FALSE
  for (workers in 2:3) {
    selected <- sites[base::seq_len(workers)]
    targets <- base::data.frame(
      SITECODE = base::rep(base::names(selected), base::lengths(selected)),
      HABITAT_CODE = base::unlist(selected, use.names = FALSE)
    )
    out <- base::file.path(root, base::paste0("workers_", workers))
    base::stopifnot(base::dir.create(out))
    utils::write.csv(targets, base::file.path(out, "targets.csv"), row.names = FALSE)
    for (stage in base::c("paseky", "stanoviste")) {
      base::message(workers, " CPU, ", stage, ", počet kombinací: ", base::nrow(targets))
      stats <- measure(stage, workers, out)
      row <- base::data.frame(workers, sites = base::length(selected),
                              targets = base::nrow(targets), stage, stats)
      summary <- base::rbind(summary, row)
      utils::write.csv(summary, summary_file, row.names = FALSE)
      base::print(row, row.names = FALSE)
      if (stats$exit_code != 0L || stats$samples == 0L) {
        failed <- TRUE
        base::message("Zkontrolujte ", base::file.path(out, base::paste0(stage, ".log")))
        break
      }
    }
  }
  base::message("Souhrn RAM: ", summary_file)
  if (failed) base::stop("Některá fáze testu selhala.")
})
