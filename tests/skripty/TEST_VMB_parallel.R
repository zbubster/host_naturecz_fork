# Spusťte z kořene repozitáře na linuxovém výpočetním uzlu MetaCentra:
# base::source("tests/skripty/TEST_VMB_parallel.R")
base::local({
  stage_file <- "tests/skripty/TEST_VMB_parallel_stage.R"
  base::stopifnot(base::file.exists(stage_file))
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

  # Explicitní spojení je důležité pro virtuální soubory v /proc.
  read_pss <- function(handle) {
    path <- base::sprintf("/proc/%d/smaps_rollup", ps::ps_pid(handle))
    con <- base::file(path, open = "rt")
    base::on.exit(base::close(con))
    lines <- base::readLines(con, warn = FALSE)
    line <- base::grep("^Pss:[[:space:]]+[0-9]+", lines, value = TRUE)
    if (!base::length(line)) return(NA_real_)
    base::as.numeric(base::sub("^Pss:[[:space:]]*([0-9]+).*", "\\1", line))
  }

  # PSS i RSS v KiB. Metriky sčítáme odděleně pouze přes celé vzorky.
  read_memory <- function(handle) {
    pss <- base::tryCatch(base::suppressWarnings(read_pss(handle)),
                          error = function(e) NA_real_)
    rss <- base::tryCatch(ps::ps_memory_info(handle)[["rss"]] / 1024,
                          error = function(e) NA_real_)
    base::c(pss = pss, rss = rss)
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
    peak <- base::c(pss = NA_real_, rss = NA_real_)
    counts <- base::c(pss = 0L, rss = 0L)
    attempts <- max_processes <- 0L
    while (job$is_alive()) {
      attempts <- attempts + 1L
      sample <- base::tryCatch({
        leader <- ps::ps_handle(job$get_pid())
        handles <- base::c(base::list(leader), ps::ps_children(leader, recursive = TRUE))
        base::vapply(handles, read_memory, base::c(pss = 0, rss = 0))
      }, error = function(e) NULL)
      if (!base::is.null(sample)) {
        max_processes <- base::max(max_processes, base::ncol(sample))
        for (metric in base::names(peak)) {
          values <- sample[metric, ]
          if (base::all(base::is.finite(values))) {
            peak[metric] <- base::max(peak[metric], base::sum(values), na.rm = TRUE)
            counts[metric] <- counts[metric] + 1L
          }
        }
      }
      base::Sys.sleep(0.25)
    }
    base::data.frame(
      exit_code = job$get_exit_status(), seconds = base::proc.time()[["elapsed"]] - started,
      peak_pss_gib = base::unname(peak["pss"]) / 1024^2,
      peak_rss_gib = base::unname(peak["rss"]) / 1024^2,
      pss_samples = base::unname(counts["pss"]), rss_samples = base::unname(counts["rss"]),
      attempts = attempts, max_processes = max_processes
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
      if (stats$pss_samples == 0L) base::message("Pro tuto fázi chybí úplné vzorky PSS.")
      if (stats$exit_code != 0L) {
        failed <- TRUE
        base::message("Zkontrolujte ", base::file.path(out, base::paste0(stage, ".log")))
        break
      }
    }
  }
  base::message("Souhrn RAM: ", summary_file)
  if (failed) base::stop("Některá fáze testu selhala.")
})
