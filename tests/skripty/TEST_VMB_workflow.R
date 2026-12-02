# Spouštějte z kořene repozitáře v samostatné relaci R s přístupem k datům HOST.
# Rscript --vanilla tests/skripty/TEST_VMB_workflow.R
targets <- tibble::tibble(
  SITECODE = "CZ0414127",
  HABITAT_CODE = base::c("9110", "9130", "6510")
)
test_root <- base::file.path("Outputs", "Test", "VMB_data_optim")
base::dir.create(test_root, recursive = TRUE, showWarnings = FALSE)
run_dir <- base::tempfile(pattern = "hradiste_", tmpdir = base::normalizePath(test_root))
base::stopifnot(base::dir.create(run_dir))
base::message("Výstupy testu: ", run_dir)

# Vrátí řádky v pořadí zadání a odhalí chybějící, nadbytečné i duplicitní klíče.
in_target_order <- function(x, label) {
  key <- function(tbl) base::paste(tbl$SITECODE, tbl$HABITAT_CODE, sep = "/")
  expected <- key(targets)
  if (!base::all(base::c("SITECODE", "HABITAT_CODE") %in% base::names(x)) ||
      base::anyDuplicated(key(x)) || !base::setequal(key(x), expected)) {
    base::stop(label, ": jiné kombinace EVL × habitat, než byly zadány.")
  }
  x[base::match(expected, key(x)), , drop = FALSE]
}

check_files <- function(manifest, types, required) {
  base::stopifnot(base::all(required %in% types),
                  base::all(base::file.exists(manifest$path)),
                  base::all(base::file.size(manifest$path) > 0))
}

base::source("R/01_stanoviste/RUN_paseky.R")
paseky <- run_paseky_workflow(
  targets = targets, output_dir = base::file.path(run_dir, "paseky"),
  parallel = FALSE, write_results = TRUE, stop_on_error = TRUE
)
p <- in_target_order(paseky$result, "Paseky")
p_log <- in_target_order(paseky$log, "Log pasek")
check_files(paseky$export, paseky$export$type, base::c("latest", "archive", "selected_pairs", "log"))
forest <- targets$HABITAT_CODE %in% base::c("9110", "9130")
metrics <- base::c("ROZLOHA_PASEKY", "ROZLOHA_HOLINY", "POCET_SEGMENTU_PASEKY")
base::stopifnot(base::identical(p_log$status, base::rep("ok", base::nrow(targets))),
                base::all(metrics %in% base::names(p)))
for (column in metrics) {
  values <- p[[column]]
  base::stopifnot(base::all(base::is.finite(values[forest]) & values[forest] >= 0),
                  base::all(base::is.na(values[!forest])))
}

pairs <- paseky$selected_pairs
base::stopifnot(base::nrow(pairs) > 0L,
                !base::anyDuplicated(pairs[base::c("SITECODE", "HABITAT_CODE", "REGION_ID")]),
                base::all(pairs$SITECODE == targets$SITECODE[1L]),
                base::all(pairs$HABITAT_CODE %in% targets$HABITAT_CODE[forest]),
                base::all(pairs$PAIR %in% base::c("VMB2_VMB0", "VMB1_VMB2", "VMB1_VMB0")),
                base::all(pairs$DATUM_NEW > pairs$DATUM_OLD))

# Použijeme standardní CSV loader, tentokrát s explicitní cestou k exportu testu.
latest <- paseky$export$path[paseky$export$type == "latest"]
base::stopifnot(base::length(latest) == 1L)
base::source("R/01_stanoviste/RUN_stanoviste.R")
stanoviste_inputs <- load_stanoviste_inputs(
  repo_root = repo_root, paseky_file = latest, config_env = stanoviste_inputs$config_env,
  keep_config_env = TRUE, vmb_by_site = TRUE
)
manifest <- stanoviste_inputs$manifest
base::stopifnot(base::identical(manifest$source[manifest$target == "tables$paseky"], latest),
                base::is.null(stanoviste_inputs$data$vmb))

stan <- run_stanoviste_workflow(
  targets = targets, output_dir = base::file.path(run_dir, "stanoviste"),
  parallel = FALSE, calculate_trend = FALSE, write_results = TRUE, stop_on_error = TRUE
)
raw <- in_target_order(stan$raw, "Surové výsledky stanovišť")
final <- in_target_order(stan$result, "Hodnocení stanovišť")
log <- in_target_order(stan$batch_log, "Log stanovišť")
base::stopifnot(base::identical(log$status, base::rep("ok", base::nrow(targets))),
                base::all(base::c("ROZLOHA", "RED_LIST", "MOZAIKA_FIN") %in% base::names(raw)),
                base::all(base::is.finite(raw$ROZLOHA) & raw$ROZLOHA > 0),
                "CELKOVE_HODNOCENI_TOLER" %in% base::names(final),
                base::all(!base::is.na(final$CELKOVE_HODNOCENI_TOLER)))
check_files(stan$export, stan$export$artifact, base::c("raw", "evaluated", "final", "batch_log"))

# Porovnání přes hranici obou workflow zahrnuje i rozdíl mezi nulou a NA.
raw_columns <- base::c("PASEKY_AREA_HA", "ROZLOHA_HOLINY", "POCET_SEGMENTU_PASEKY")
base::stopifnot(base::all(raw_columns %in% base::names(raw)))
for (i in base::seq_along(metrics)) {
  if (!base::isTRUE(base::all.equal(raw[[raw_columns[i]]], p[[metrics[i]]], tolerance = 1e-8))) {
    base::stop("Neshoda mezi exportem pasek a výsledkem stanovišť: ", raw_columns[i])
  }
}

base::message("OK: paseky i hodnocení stanovišť prošly. Výstupy: ", run_dir)
