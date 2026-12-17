# Spuštění z kořene projektu
# Rscript tests/skripty/TEST_minimiareal_jednotky.R
# Nebo base::source("tests/skripty/TEST_minimiareal_jednotky.R", encoding = "UTF-8")
#
# Test bez sítě AOPK. Vstupy mimo minimiareál jsou syntetické.
# Při neshodě nejprve vytiskne výsledky všech případů a pak skončí chybou.

base::local({
  for (pkg in base::c("sf", "units", "readr", "magrittr", "dplyr")) {
    if (!base::requireNamespace(pkg, quietly = TRUE)) base::stop("Chybí balíček ", pkg)
  }
  if (utils::packageVersion("dplyr") < "1.1.0") base::stop("Je potřeba dplyr >= 1.1.0.")

  for (script in base::c(
    "functions/FUN_stanoviste_prostor.R",
    "functions/FUN_stanoviste_klicove_parametry.R",
    "functions/FUN_stanoviste_druhy.R",
    "orchestrator/stanoviste_input_validator.R",
    "orchestrator/stanoviste_load_inputs.R",
    "orchestrator/stanoviste_central_orchestrator.R"
  )) {
    base::source(base::file.path("R/01_stanoviste", script),
                 local = TRUE, encoding = "UTF-8")
  }

  # Nezávislá reference pro 9130 / L5.1. Při změně zdroje test vyžaduje revizi.
  raw <- readr::read_csv(
    "Data/Input/minimisize.csv", locale = readr::locale(encoding = "Windows-1250"),
    col_types = readr::cols(HABITAT = readr::col_character()), show_col_types = FALSE
  ) |>
    dplyr::filter(HABITAT == "9130")
  base::stopifnot(base::nrow(raw) == 1L, raw$BIOTOP == "L5.1", raw$MINIMISIZE == 400000)

  # Z konfigurace vyhodnotíme přesně přiřazení minimisize, bez čtení síťových dat.
  cfg <- base::new.env(parent = base::baseenv())
  cfg$`%>%` <- magrittr::`%>%`
  exprs <- base::parse(file = "R/00_config/03_n2k_data_stanoviste.R", encoding = "UTF-8")
  idx <- base::which(base::vapply(exprs, function(x) {
    base::is.call(x) && base::identical(x[[1L]], base::quote(`<-`)) &&
      base::identical(x[[2L]], base::quote(minimisize))
  }, base::logical(1)))
  if (base::length(idx) != 1L) base::stop("Ověřte přiřazení minimisize v konfiguraci.")
  base::eval(exprs[[idx]], envir = cfg)

  # Obdélníky s celočíselnými souřadnicemi v metrech. EVL obsahuje celý segment.
  box <- function(x, y, width, height) {
    sf::st_as_sfc(sf::st_bbox(base::c(
      xmin = x, ymin = y, xmax = x + width, ymax = y + height
    ), crs = sf::st_crs(5514)))
  }
  cfg$evl <- sf::st_sf(
    SITECODE = "TEST", NAZEV = "Test 9130",
    geometry = box(-750100, -1050100, 1300, 700)
  )
  cfg$czechia_line <- sf::st_boundary(sf::st_geometry(cfg$evl))
  cfg$habitat_areas_2022 <- base::data.frame(HABITAT = "9130", TOTAL_AREA_ALL = 1e8)
  bod <- sf::st_as_sf(base::data.frame(
    X = -749999, Y = -1049999.5, DRUH = "Test", NEGATIVNI = 0L,
    DATUM_OD = base::as.Date("2024-01-01"), POKRYVN = "3"
  ), coords = base::c("X", "Y"), crs = 5514)
  cfg$redlist_species <- cfg$invasive_species <- cfg$expansive_species <- bod
  cfg$load_vmb <- function(...) base::stop("Test nesmí číst externí VMB.")

  # Skutečný import vstupů, pouze paseky jsou v dočasném souboru.
  tmp <- base::tempfile(fileext = ".csv")
  inputs <- base::tryCatch({
    readr::write_csv2(base::data.frame(
      SITECODE = "TEST", HABITAT_CODE = "9130", ROZLOHA_PASEKY = 0,
      ROZLOHA_HOLINY = 0, POCET_SEGMENTU_PASEKY = 0L
    ), tmp)
    load_stanoviste_inputs(config_env = cfg, paseky_file = tmp, vmb_by_site = TRUE)
  }, finally = base::unlink(tmp))

  limit <- function(x) x$MINIMISIZE[x$HABITAT == "9130"]
  base::message("9130 | CSV [m²] = ", raw$MINIMISIZE,
                " | konfigurace = ", limit(cfg$minimisize),
                " | tables$minimisize = ", limit(inputs$tables$minimisize),
                " | očekávaný práh [ha] = 40")

  # První dvě plochy rozliší chybný práh 40 m², další tři správný práh 40 ha.
  cases <- base::data.frame(
    width = base::c(39, 40, 999, 1000, 1001),
    height = base::c(1, 1, 400, 400, 400),
    jadra = base::c(0L, 0L, 0L, 1L, 1L)
  )

  run_case <- function(i) {
    z <- cases[i, ]
    d <- inputs$data
    d$vmb <- sf::st_sf(
      OBJECTID = 1L, SEGMENT_ID = 1L, HABITAT = "9130", BIOTOP = "L5.1",
      STEJ_PR = 100, DG = "0", RB = "V", TD = "P", SF = "P", KVALITA = 1L,
      MD = 1L, DATUM = base::as.Date("2023-01-01"), ROK_AKT.y = 2023L,
      FSB_EVAL = "L", BIOTOP_SEZ = "L5.1 (100)",
      geometry = box(-750000, -1050000, z$width, z$height)
    )

    # Běžná cesta přes orchestrátor včetně skutečného ořezu a předání limitu.
    actual <- stanoviste_eval(
      hab_code = "9130", site_code = "TEST", data = d, tables = inputs$tables,
      return_components = TRUE
    )$prostor

    # Stejná geometrie a funkce, tentokrát s explicitním prahem z CSV v m².
    g <- sf::st_geometry(d$site)
    control <- stanoviste_prostor(
      hab_code = "9130", site_code = "TEST", site = d$site, vmb = d$vmb,
      vmb_target = stanoviste_vmb_target(d$vmb, g, "9130"), site_geom = g,
      paseky = inputs$tables$paseky, czechia_line = d$czechia_line,
      minimisize = dplyr::select(raw, HABITAT, MINIMISIZE)
    )
    out <- dplyr::bind_rows(actual, control)
    base::stopifnot(base::nrow(out) == 2L)
    area <- z$width * z$height
    base::data.frame(
      cesta = base::c("workflow", "CSV_m2"), plocha_m2 = area, mereno_m2 = out$ROZLOHA * 10000,
      prah_ha = out$MINIMIAREAL_HODNOTA, jadra = out$MINIMIAREAL_JADRA,
      ocek_jadra = z$jadra, podil_pct = out$MINIMIAREAL,
      ocek_pct = 100 * z$jadra,
      ok = base::abs(out$ROZLOHA - area / 10000) < 1e-9 &
           base::abs(out$MINIMIAREAL_HODNOTA - 40) < 1e-9 &
           out$MINIMIAREAL_JADRA == z$jadra &
           base::abs(out$MINIMIAREAL - 100 * z$jadra) < 1e-8
    )
  }

  report <- dplyr::bind_rows(base::lapply(base::seq_len(base::nrow(cases)), run_case))
  base::print(base::as.data.frame(report), row.names = FALSE)
  w <- report[report$cesta == "workflow", ]
  ref <- report[report$cesta == "CSV_m2", ]
  if (base::isTRUE(base::all(w$ok))) {
    base::message("OK: workflow používá 40 ha a správně vyhodnocuje obě strany hranice.")
  } else if (base::isTRUE(base::all(ref$ok) &&
                          base::all(base::abs(w$mereno_m2 - w$plocha_m2) < 1e-8) &&
                          base::all(base::abs(w$prah_ha - 0.004) < 1e-9) &&
                          base::all(w$jadra == (w$plocha_m2 >= 40)) &&
                          base::all(w$podil_pct == 100 * w$jadra))) {
    base::stop("Potvrzeno: workflow používá 40 m² místo 40 ha. Kontrola s CSV v m² prošla.",
               call. = FALSE)
  } else {
    base::stop("Neshoda výsledků. Zkontrolujte tabulku, příčinu nelze jednoznačně určit.",
               call. = FALSE)
  }
})
