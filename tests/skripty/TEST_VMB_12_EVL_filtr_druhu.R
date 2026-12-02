# Z kořene repozitáře: base::source("tests/skripty/TEST_VMB_12_EVL_filtr_druhu.R")
# Referenční adresář lze změnit proměnnou HOST_VMB_SPECIES_REFERENCE.
# Pro srovnatelný kontrolní běh nastavte HOST_VMB_SPECIES_CONTROL=1.
control <- base::identical(base::Sys.getenv("HOST_VMB_SPECIES_CONTROL"), "1")
reference_dir <- base::file.path(base::Sys.getenv("HOST_VMB_SPECIES_REFERENCE",
  unset = "Outputs/Test/VMB_parallel/EVL12_stanoviste_z_exportu_77148444bb239"), "workers_3")
reference_raw <- base::file.path(reference_dir, "raw_success.rds")
keys <- base::c("SITECODE", "HABITAT_CODE")
ordered <- function(x) x[base::order(x$SITECODE, x$HABITAT_CODE), , drop = FALSE]

if (base::Sys.getenv("HOST_TEST_STAGE") != "stanoviste") {
  base::local({
    base::source("tests/skripty/vmb_benchmark_helpers.R", local = TRUE)
    targets <- utils::read.csv(base::file.path(reference_dir, "targets.csv"), colClasses = "character")
    latest <- base::file.path(reference_dir, "paseky", "paseky_results_latest.csv")
    reference <- ordered(base::readRDS(reference_raw))
    base::stopifnot(base::file.exists(latest), base::nrow(targets) == 53L,
                    base::length(base::unique(targets$SITECODE)) == 12L,
                    !base::anyDuplicated(targets[keys]), !base::anyDuplicated(reference[keys]),
                    base::nrow(reference) == base::nrow(targets),
                    base::nrow(dplyr::anti_join(targets, reference, by = keys)) == 0L)
    scenario <- base::list(workers = 3L, targets = targets[keys], paseky_file = latest)
    prefix <- if (control) "EVL12_kontrola_druhu_" else "EVL12_filtr_druhu_"
    run_vmb_benchmark(base::list(scenario), prefix,
                      stage_file = "tests/skripty/TEST_VMB_12_EVL_filtr_druhu.R")
  })
} else {
  out <- base::Sys.getenv("HOST_TEST_OUTPUT")
  targets <- utils::read.csv(base::file.path(out, "targets.csv"), colClasses = "character")
  base::source("R/01_stanoviste/RUN_stanoviste.R")
  base::source("R/00_config/make_wkt_site.R")
  # Hodnoticí číselníky už připravil runner. Uvolníme prostředí konfigurace
  # s celostátními sf objekty a zdrojovými tabulkami, jakmile načteme správné paseky.
  stan_inputs_latest <- base::file.path(out, "paseky", "paseky_results_latest.csv")
  stan_inputs <- load_stanoviste_inputs(repo_root, paseky_file = stan_inputs_latest,
    config_env = stanoviste_inputs$config_env, keep_config_env = FALSE, vmb_by_site = TRUE)
  species_tables <- base::c("red_list_species", "invasive_species", "expansive_species")
  sites_sf <- stan_inputs$data$site
  boxes <- base::vapply(base::unique(targets$SITECODE), function(code) {
    site <- dplyr::filter(sites_sf, .data$SITECODE == .env$code)
    base::stopifnot(base::nrow(site) > 0L)
    make_wkt_site(site, buffer_m = 500)
  }, base::character(1))
  boxes <- sf::st_as_sfc(base::unname(boxes), crs = 5514)
  stanoviste_inputs <- stan_inputs
  base::rm(stan_inputs, sites_sf)
  base::invisible(base::gc())

  # Vstupní CSV se v konfiguraci převádějí na body. Zachováme všechny
  # atributy i původní pořadí bodů (včetně opakovaných nálezů a bodů na hraně).
  filter_points <- function(layer, boxes) {
    base::stopifnot(base::inherits(layer, "sf"), !base::is.na(sf::st_crs(layer)),
                    base::all(sf::st_geometry_type(layer) == "POINT"))
    geom <- sf::st_geometry(layer)
    if (!base::isTRUE(sf::st_crs(geom) == sf::st_crs(5514))) geom <- sf::st_transform(geom, 5514)
    xy <- sf::st_coordinates(geom)
    base::stopifnot(base::nrow(xy) == base::nrow(layer))
    keep <- base::rep(FALSE, base::nrow(layer))
    for (i in base::seq_along(boxes)) {
      bb <- sf::st_bbox(boxes[i])
      keep <- keep | (xy[, "X"] >= bb["xmin"] & xy[, "X"] <= bb["xmax"] &
                      xy[, "Y"] >= bb["ymin"] & xy[, "Y"] <= bb["ymax"])
    }
    layer[base::which(keep), , drop = FALSE]
  }

  stats <- base::list()
  for (name in species_tables) {
    full <- stanoviste_inputs$tables[[name]]
    start <- base::proc.time()[["elapsed"]]
    part <- if (control) full else filter_points(full, boxes)
    stats[[name]] <- base::data.frame(filtered = !control, layer = name, rows_before = base::nrow(full),
      rows_after = base::nrow(part), mib_before = base::as.numeric(utils::object.size(full)) / 1024^2,
      mib_after = base::as.numeric(utils::object.size(part)) / 1024^2,
      filter_seconds = base::proc.time()[["elapsed"]] - start)
    stanoviste_inputs$tables[[name]] <- part
    base::rm(full, part)
    base::invisible(base::gc())
  }
  stats <- dplyr::bind_rows(stats)
  utils::write.csv(stats, base::file.path(out, "species_filter.csv"), row.names = FALSE)
  base::print(stats, row.names = FALSE)

  base::options(future.globals.maxSize = 24 * 1024^3)
  result <- run_stanoviste_workflow(targets = targets, parallel = TRUE, workers = 3L,
    parallel_plan = "multicore", calculate_trend = FALSE, stop_on_error = TRUE,
    write_results = TRUE, output_dir = base::file.path(out, "stanoviste"))

  expected <- ordered(base::readRDS(reference_raw))
  actual <- ordered(result$raw)
  base::stopifnot(base::nrow(actual) == 53L, base::nrow(result$result) == 53L,
                  base::all(result$batch_log$status == "ok"),
                  base::setequal(base::names(actual), base::names(expected)),
                  base::identical(actual$SITECODE, expected$SITECODE),
                  base::identical(actual$HABITAT_CODE, expected$HABITAT_CODE))
  compare <- base::lapply(base::names(expected), function(column) {
    a <- actual[[column]]
    b <- expected[[column]]
    equal <- base::vapply(base::seq_along(a), function(i) {
      base::isTRUE(base::all.equal(a[[i]], b[[i]], tolerance = 1e-8))
    }, base::logical(1))
    base::data.frame(actual[keys], column = column, equal = equal)
  })
  compare <- dplyr::bind_rows(compare)
  utils::write.csv(compare, base::file.path(out, "comparison.csv"), row.names = FALSE)
  if (!base::all(compare$equal)) base::stop("Odchylka od referenčního běhu. Viz comparison.csv.")
  base::message("Výsledky všech 53 kombinací odpovídají referenčnímu běhu.")
}
