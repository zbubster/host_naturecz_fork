# HOST | Hodnocení přírodních stanovišť v EVL

Výpočet odpovídá na dvě otázky. Jakou rozlohu a vlastnosti má dané stanoviště v evropsky významné lokalitě (EVL)? Splňují rozloha a kvalita stanovené cílové hodnoty? První odpověď najdete v `raw`, druhou v `evaluated`. Pokud přidáte předchozí období, `result` obsahuje i trend.

Jednotkou výpočtu je **jedna dvojice `SITECODE × HABITAT_CODE`**. Vstupní tabulka `targets` má pro každou dvojici jeden řádek. Oba sloupce uchovávejte jako text, zejména kvůli kódům jako `91E0` a `40A0`. Používejte kódy z dat bez dodatečných značek prioritních stanovišť.

Dokumentace popisuje implementaci podle [commitu 41c0b98](https://github.com/zbubster/host_naturecz_fork/tree/41c0b98b0c4f7868234a05b1fcf0e2b52651be92) a [opravu jednotek minimiareálu 1bf5465](https://github.com/zbubster/host_naturecz_fork/commit/1bf5465a9310880cb85c50d1398dbd4ab77cc7f0). Týká se hodnocení stanovišť včetně druhových indikátorů. Samostatné hodnocení živočichů a rostlin v `R/02_druhy` má vlastní postup.

## Jak vybrat způsob spuštění

| Potřebuji | Funkce | Co dostanu |
|---|---|---|
| Ověřit paseky pro jednu dvojici | `run_paseky_once()` | Jeden řádek bez zápisu |
| Aktualizovat paseky pro dávku | `run_paseky_workflow()` | `result`, `selected_pairs`, `log`, `settings`, `export` |
| Rozebrat jedno stanoviště | `run_stanoviste_once(..., return_components = TRUE)` | `result`, `paseky`, `klic`, `druhy`, `prostor` |
| Přepočítat jen jeden blok parametrů | `stanoviste_klic()`, `stanoviste_druhy()` nebo `stanoviste_prostor()` | Jeden řádek příslušného bloku |
| Spočítat parametry více dvojic | `run_stanoviste_batch()` | `results`, `log`, `settings`, případně `components` |
| Vyhodnotit už spočítané hodnoty | `stanoviste_hodnoceni()` | Stav a při `return_detail = TRUE` i rozpis limitů |
| Získat celé hodnocení včetně volitelného trendu | `run_stanoviste_workflow()` po přípravě pasek | `raw`, `evaluated`, `result`, `batch_log`, `export` |

[První běh](#první-běh) · [Paseky](#paseky) · [Parametry stanoviště](#parametry-stanoviště) · [Hodnocení a trend](#hodnocení-a-trend) · [Export a kontroly](#export-a-kontroly) · [Přehled skriptů](#přehled-skriptů) · [Limitace](#limitace) · [Napojení na raopkdata](#napojení-na-raopkdata)

## Příprava prostředí a dat

Otevřete `host_naturecz.Rproj` a spusťte čistou relaci R v kořeni repozitáře. Cesty v příkladech i konfiguraci jsou vztažené k tomuto adresáři. Funkce projektu se načítají přes `base::source()`. Potřebujete R s podporou `|>`, `dplyr` s funkcí `reframe()`, funkční `sf` s GDAL, GEOS a PROJ, `units` a balíčky z [konfigurace](../00_config/00_n2k_config.R). Konfigurace se pokouší chybějící balíčky instalovat, včetně `jonasgaigr/rn2kcz` z GitHubu. Pro paralelní běh připravte též `future` a `future.apply`.

| Vstup | Kde ho ověřit | Co ovlivňuje |
|---|---|---|
| Polygony EVL, předměty ochrany | `evl` nebo `evl_sjtsk`, `sites_habitats` nebo `sites_habitats_evl` | Výběr dvojic, ořez a plocha EVL |
| Vrstva mapování biotopů (VMB) | [load_vmb.R](../00_config/load_vmb.R), síťové SHP, DBF a doprovodné CSV | Původní mapování VMB1, první aktualizace VMB2, aktuální VMB0 |
| Nálezy NDOP | `slozka_lokal` a soubory `export_redlist.csv`, `export_invaze.csv`, `export_expanze.csv` | Body druhů červeného seznamu, invazních a expanzních druhů |
| Hranice a minimální plochy | `Data/Input/VMB_HraniceCR.shp` a `Data/Input/minimisize.csv` | Vnější mozaika, minimiareál, limity |
| Celostátní rozlohy | `Outputs/Data/stanoviste/celkova_rozloha/stanoviste_rozloha_cr_a1.csv` | Jmenovatel relativní rozlohy. Zkontrolujte ročník, oba objekty `habitat_areas_2022` a `habitat_areas_a1` v konfiguraci čtou stejnou cestu. |
| Cílové hodnoty a číselníky | `limity_stan` či `limity_stanoviste`, případně `Data/Input/limity_stanoviste.csv`, SDO II, údaje o orgánu ochrany přírody (OOP), číselníky habitatů a indikátorů | Volba limitu, interpretace a systémový export |
| Výsledek pasek | `Outputs/Data/stanoviste/paseky/paseky_results_latest.csv` | Plocha pasek a holin v ha, počet segmentů |

Samotný klon repozitáře k výpočtu nestačí. Před spuštěním ověřte lokální cesty, přístup k síti AOPK a rozsah oprávnění k citlivým nálezům. Na Linuxu nebo MetaCentru zkontrolujte i cesty začínající `S:/` a `//bali.nature.cz/`. Samotné `load_vmb()` čte také historické CSV pasek, i když pro hodnocení máte vlastní nový export. Konfigurace spouští celé skripty, takže například nedostupná druhová CSV mohou zastavit už inicializaci pasek.

## První běh

### Paseky → stanoviště → hodnocení

Obě fáze spojuje soubor. `run_stanoviste_workflow()` začne výpočtem parametrů nad už připravenými pasekami. **Načtěte `RUN_stanoviste.R` až po exportu pasek.** V okamžiku načtení totiž vznikají `stanoviste_inputs` a `stanoviste_hodnoceni_inputs`. Pozdější změna CSV tyto objekty sama neaktualizuje.

Následující příklad projde obě fáze sekvenčně pro všechny předměty jedné EVL. Spusťte ho v samostatné pracovní kopii se vstupními daty. Kontrola chrání existující společný soubor `latest`. Máte-li už kompletní paseky, přejděte na následující příklad.

```r
base::source("R/01_stanoviste/RUN_paseky.R")
cil <- "CZ0414127"
targets <- get_paseky_inputs()$targets |>
  dplyr::filter(SITECODE == cil) |>
  dplyr::distinct(SITECODE, HABITAT_CODE)
base::stopifnot(base::nrow(targets) > 0L)

latest <- "Outputs/Data/stanoviste/paseky/paseky_results_latest.csv"
base::stopifnot(!base::file.exists(latest))
p <- run_paseky_workflow(
  targets = targets, parallel = FALSE, write_results = TRUE
)
base::stopifnot(base::all(p$log$status == "ok"), base::file.exists(latest))
base::print(p$export)

base::source("R/01_stanoviste/RUN_stanoviste.R")
chybi <- dplyr::anti_join(
  targets, stanoviste_inputs$tables$paseky,
  by = base::c("SITECODE", "HABITAT_CODE")
)
base::stopifnot(base::nrow(chybi) == 0L)

vysledek <- run_stanoviste_workflow(
  targets = targets, parallel = FALSE,
  calculate_trend = FALSE, write_results = FALSE
)
base::stopifnot(base::nrow(vysledek$result) == base::nrow(targets))
vysledek$result |>
  dplyr::select(SITECODE, HABITAT_CODE, ROZLOHA, ROZLOHA_STAV,
                KVALITA, KVALITA_STAV, CELKOVE_HODNOCENI)
```

`write_results = FALSE` u stanovišť ponechá hodnocení v paměti. U pasek je v tomto příkladu zápis zapnutý kvůli předání dat. Pro úplnou aktualizaci použijte všechny řádky `get_paseky_inputs()$targets`. Export vždy nahrazuje celý `latest`, řádky se nepřipojují. `overwrite_archive = FALSE` chrání datovaný archiv, nikoli obsah `latest` z jiného dne.

### Pokračování z hotových pasek

V nové relaci ověřte původ souboru v manifestu. Pokud výchozí CSV chybí, režim po lokalitách zkusí starší `vmb_paseky_file`. Následující kontrola tomuto náhradnímu načtení předejde.

```r
base::stopifnot(base::file.exists(
  "Outputs/Data/stanoviste/paseky/paseky_results_latest.csv"
))
base::source("R/01_stanoviste/RUN_stanoviste.R")
base::print(stanoviste_inputs$manifest)
targets <- stanoviste_inputs$tables$paseky |>
  dplyr::distinct(SITECODE, HABITAT_CODE)
base::stopifnot(base::nrow(targets) > 0L)
s <- targets$SITECODE[[1L]]
h <- targets$HABITAT_CODE[[1L]]
jeden <- run_stanoviste_once(s, h, return_components = TRUE)
base::print(jeden$result)
base::print(jeden$prostor)
```

Tady vybíráme jen dvojice obsažené v exportu. Při kontrole úplnosti vůči předmětům ochrany porovnejte export s nezávislým seznamem z konfigurace pomocí `anti_join()` jako výše. Jednu dvojici lze z příkazové řádky spočítat i přes `Rscript R/01_stanoviste/RUN_stanoviste.R CZ0414127 9130`. Vypíše surové parametry. Při načítání tohoto skriptu z jiného neinteraktivního skriptu pozor na vlastní argumenty příkazové řádky, které vstupní skript převezme.

### Paralelní dávka

Obě dávkové funkce rozdělí cíle podle `SITECODE`. Jeden proces načte výřez lokality a postupně zpracuje její habitaty. U jedné EVL se tedy ani deset habitatů nerozdělí mezi deset procesů. Po výpočtu se pořadí dohledá přes `.target_id`. Hodnocení, trend a export navazují po spojení výsledků.

```r
# Navazuje na hotové paseky. Vybereme nejvýše tři EVL.
vyber <- utils::head(base::unique(targets$SITECODE), 3L)
davka <- dplyr::filter(targets, SITECODE %in% vyber)

# Volitelná kontrola nového výpočtu pasek bez změny uložených dat.
base::source("R/01_stanoviste/RUN_paseky.R")
kontrola <- run_paseky_workflow(
  targets = davka, parallel = TRUE, workers = 2L,
  parallel_plan = "multisession", write_results = FALSE
)
base::print(kontrola$selected_pairs)

# Stanoviště používají dříve načtené paseky.
batch <- run_stanoviste_batch(
  targets = davka, parallel = TRUE, workers = 2L,
  parallel_plan = "multisession", stop_on_error = FALSE
)
base::print(batch$settings)
dplyr::filter(batch$log, status == "error")
```

| Nastavení | Paseky | Stanoviště |
|---|---|---|
| `parallel` | Výchozí `TRUE` | Ve funkcích `run_stanoviste_*` pro dávky výchozí `FALSE`. Přímé `stanoviste_batch()` má `TRUE`. |
| `parallel_plan` | `NULL` vybírá na Windows `multisession`, jinak `multicore` | Ve veřejných dávkových funkcích výchozí `"multisession"` |
| `workers` | Při `NULL` se odvozuje z dostupných jader | Totéž. Počet procesů volte podle dostupné RAM. |
| `future_seed` | Výchozí `TRUE` pro `future.apply` | Totéž |
| `stop_on_error` | Výchozí `TRUE` vyvolá chybu při neúspěšné dávce | Totéž. Pro diagnostiku použijte `FALSE` a zkontrolujte `log$error_message`. |

`parallel = FALSE` vynutí sekvenční běh. `multisession` vytváří samostatné relace R, `multicore` využívá větvení procesu na podporovaných systémech. Před volbou druhé možnosti ověřte `future::supportsMulticore()`. Pro opakování problematické kombinace použijte `run_stanoviste_once()`. Přímá funkce `stanoviste_batch()` má na rozdíl od `run_stanoviste_batch()` výchozí `stop_on_error = FALSE`. Při chybě celé dávky ještě před rozdělením úloh zkontrolujte konfiguraci a typ geometrie nálezů.

## Paseky

### Od výřezu VMB k jednomu řádku

1. `RUN_paseky.R` zpřístupní funkce. `get_paseky_inputs()` volá `load_paseky_inputs()` a `paseky_validate_inputs()`. Sjednotí názvy klíčů, vynechá prázdné hodnoty, odstraní duplicity a ověří existenci EVL. Bez vlastních `targets` může použít uložené vstupy. `run_paseky_once()` uchovává i poslední lesní lokalitu. Po změně dat použijte `force_reload = TRUE`.
2. `is_paseky_forest()` rozhoduje podle prvního znaku kódu (`9` nebo `L`). Dávka bez lesního cíle v dané EVL pro ni vůbec nečte VMB. Pro ostatní EVL volá `paseky_batch()` funkci `load_paseky_site()` jednou na lokalitu.
3. `make_wkt_site(site, buffer_m = 500)` převede všechny části EVL do EPSG:5514, vytvoří obdélníkovou obálku a rozšíří každou stranu o 500 m. `load_vmb(vmb_x, wkt_filter = wkt)` předá obálku do `sf::st_read()` a přes GDAL VRT a SQL vybere z DBF atributy příslušných `SEGMENT_ID`. Při prázdném filtru se čtou celé vrstvy. Přesná hranice EVL se uplatní až při průniku.
4. `stanoviste_paseky()` zavolá `paseky_spat()` pro tři dvojice. Ze starší vrstvy bere lesní biotopy daného habitatu, případně přímo český kód biotopu. Z nové vrstvy vybírá segmenty s okrskem `REGION_ID`. Obě mapování ořízne sjednocenou EVL a ponechá polygonové průniky.
5. Pro každou dvojici v rámci EVL, habitatu a okrsku porovná maxima `DATUM_NEW` a `DATUM_OLD`. Obě musí existovat a novější musí být **striktně větší**. Z přípustných párů vybere první v pořadí `VMB2_VMB0`, `VMB1_VMB2`, `VMB1_VMB0`. Jde o výběr za okrsek, podmínka se nevyhodnocuje zvlášť pro každý průnik. Dřívější `paseky_select_pairs()` se již nevolá.
6. `paseky_sum()` sečte příspěvky vybraných dvojic za celou EVL a habitat. Vrací `ROZLOHA_PASEKY` a `ROZLOHA_HOLINY` v ha a počet různých neprázdných `SEGMENT_ID_NEW` s pasekou v `POCET_SEGMENTU_PASEKY`.

**Příklad výběru.** Pokud jsou data mapování postupně 2004, 2014 a 2014, porovnání VMB2 s VMB0 odpadne. Mají-li obě zbývající dvojice průnik, vyhraje VMB1 s VMB2. Proto při kontrole nulového výsledku prohlédněte i `selected_pairs`. U lesa může nula znamenat také absenci použitelné dvojice. Nelesní cíl má vlastní řádek se třemi `NA`.

**Příklad plochy.** Příspěvek je plocha průniku v m² × `STEJ_PR_ORIG / 100` × `STEJ_PR_UPDATE / 100`. Průnik 20 000 m² při zastoupení 80 % a 75 % přispěje 12 000 m², tedy 1,2 ha. Pasekou jsou `LP` a `X10`, v letech `ROK_AKT_UPDATE` 2007–2012 také `X11`, `X12A` a `X12B`. Holinou je paseka s váženou plochou jednotlivého průniku **nad** 10 000 m². Přesně 1 ha podmínku nesplní.

### Kontrola jedné lesní dvojice

```r
base::source("R/01_stanoviste/RUN_paseky.R")
les <- run_paseky_once(site_code = "CZ0414127", hab_code = "9130")
vstup <- get_paseky_inputs()
lok <- load_paseky_site(vstup$data, "CZ0414127")
detail <- stanoviste_paseky(
  hab_code = "9130", site_code = "CZ0414127", site = lok$site,
  vmb1_base = lok$vmb1_base, vmb2_base = lok$vmb2_base,
  vmb2_update = lok$vmb2_update, vmb0_update = lok$vmb0_update,
  return_selected_pairs = TRUE
)
base::print(detail$selected_pairs)

# Diagnostika jednoho páru před výběrem vítězů podle okrsků.
prunik <- paseky_spat(
  hab_code = "9130", site_code = "CZ0414127", site = lok$site,
  vmb_old = lok$vmb2_base, vmb_new = lok$vmb0_update, pair = "VMB2_VMB0"
)
paseky_sum("9130", "CZ0414127", paseky_detail = prunik)
```

Poslední součet platí pouze pro zkoumanou dvojici. Pro návazné hodnocení použijte `detail$result` nebo výsledek celého běhu. `paseky_export()` přijímá přímo výstup `paseky_batch()` s položkou `results`. Veřejná funkce `run_paseky_workflow()` ji přejmenovává na `result`.

## Parametry stanoviště

### Příprava lokality a předání dat

`load_stanoviste_inputs()` vrací `data` (EVL, VMB, hranice ČR), `tables` (paseky, plochy, minimiareály a nálezy), `manifest` a volitelně `config_env`. Při přímém volání má `vmb_by_site = FALSE` a načte celou aktuální VMB. `RUN_stanoviste.R` nastaví `vmb_by_site = TRUE` a `keep_config_env = TRUE`. V takovém případě je počáteční `data$vmb` prázdné (`NULL`) a `data$vmb_root` určuje kořen projektu.

V dávce provede `stanoviste_species_subset()` ještě před rozdělením úloh společný výběr tří bodových vrstev NDOP. Bod musí ležet alespoň v jedné rozšířené obálce cílových EVL včetně okraje. Porovnání souřadnic probíhá v EPSG:5514. Výběr zachová původní řádky, jejich pořadí i opakované nálezy. Překryv obálek řádek nezdvojí. Vstup musí mít známé CRS a geometrii `POINT`. Při samostatném `run_stanoviste_once()` tento dávkový předvýběr neprobíhá.

`stanoviste_site_data()` opraví geometrii EVL, sjednotí více částí a při sjednocení přepočte `SHAPE_AREA`. Pro lokalitu načte VMB0 s přesahem 500 m. `stanoviste_normalize_vmb()` sjednotí identifikátor objektu, textové kódy a datum. `run_stanoviste_once()` uchovává poslední lokalitu v paměti. Při změně vstupů načtěte znovu vstupní skript.

`stanoviste_eval()` zavolá `stanoviste_validate_inputs()`, vybere právě jeden řádek pasek a připraví `vmb_target`. Funkce `stanoviste_vmb_target()` nejprve filtruje `HABITAT`, pak provede průnik s EVL, vybere plošné části a dopočte `plo_bio_m2_site = AREA_real × STEJ_PR / 100`. Všechny tři bloky dostanou stejný výřez. Celá místní `vmb` zůstává k dispozici kvůli okolním biotopům.

### Samostatný výpočet tří bloků

Příklad používá `s`, `h` a `stanoviste_inputs` z části o hotových pasekách. Po přípravě objektů `d`, `tab`, `pas`, `g` a `v` stačí spustit jen požadovaný blok. Výpočty jednotlivých indikátorů uvnitř bloku sdílejí mezivýsledky. Pro jediný indikátor vyberte odpovídající sloupec.

```r
d <- stanoviste_site_data(stanoviste_inputs$data, s)
tab <- stanoviste_inputs$tables
stanoviste_validate_inputs(hab_code = h, site_code = s, data = d, tables = tab)
pas <- dplyr::filter(tab$paseky, SITECODE == s, HABITAT_CODE == h)
base::stopifnot(base::nrow(pas) == 1L)
g <- sf::st_geometry(d$site)
v <- stanoviste_vmb_target(vmb = d$vmb, site_geom = g, hab_code = h)

klic <- stanoviste_klic(
  hab_code = h, site_code = s, vmb = d$vmb, vmb_target = v,
  site = d$site, paseky = pas, habitat_areas = tab$habitat_areas
)
dplyr::select(klic, ROZLOHA, KVALITA, TYPICKE_DRUHY)

druhy <- stanoviste_druhy(
  hab_code = h, site_code = s, vmb = d$vmb, vmb_target = v,
  site = d$site, paseky = pas, red_list_species = tab$red_list_species,
  invasive_species = tab$invasive_species, expansive_species = tab$expansive_species
)
dplyr::select(druhy, INVASIVE, INVASIVE_LIST)

# Při přímém volání připravíme kopii v m². V tab$minimisize zůstanou ha.
minimisize_m2 <- tab$minimisize |>
  dplyr::mutate(MINIMISIZE = MINIMISIZE * 10000)

prostor <- stanoviste_prostor(
  hab_code = h, site_code = s, vmb = d$vmb, vmb_target = v,
  site = d$site, site_geom = g, paseky = pas,
  minimisize = minimisize_m2, czechia_line = d$czechia_line
)
dplyr::select(prostor, MINIMIAREAL, MINIMIAREAL_JADRA, MOZAIKA_FIN)
```

Při společném výpočtu `stanoviste_eval()` ověří jeden řádek každé komponenty a oba klíče. Rozpětí dostupných konečných hodnot `ROZLOHA` smí být nejvýše 10⁻⁶ ha, rozdíl výměr pasek nejvýše 10⁻⁸ ha. Poté spojí výsledky podle obou kódů. U dávky s `return_components = TRUE` najdete rozpis v `batch$components` pod jménem `SITECODE__HABITAT_CODE`.

### Klíčové parametry

`stanoviste_klic()` přičte k součtu vážených ploch segmentů plochu pasek. Výsledek v ha tvoří `ROZLOHA`. Plocha pasek vstupuje i do jmenovatele vah. Například 8 ha mapovaného stanoviště a 2 ha pasek dává rozlohu 10 ha a segment o 1 ha má váhu 0,1.

| Výstup | Výklad |
|---|---|
| `KVALITA` | Třídy 1–4 získají skóre 3, 2, 1, 0. U `W` v DG či RB, chybějící kvality nebo nuly je skóre 0. Výsledek je 4 minus plošně vážený součet skóre. Nižší hodnota je příznivější. |
| `TYPICKE_DRUHY`, `REPRE`, `REPRE_SDF` | Vycházejí z atributů TD, RB a degradace. Typické druhy se odvozují z mapování, jejich výpočet nevyžaduje seznam bodových nálezů. |
| `CONSERVATION`, `DEGREE_OF_CONSERVATION`, `GOOD_DOC_AREA_HA` | Zachovalost, vážený podíl a plocha v ha se strukturou a funkcemi SF v kategoriích P nebo MP. U jednotlivých ukazatelů se liší pravidla pro W a chybějící údaje. |
| `MRTVE_DREVO`, `KALAMITA_POLOM` | Vážené skóre z MD pro kódy začínající `9`, jinak `NA`. |
| `SITE_AREA_PERC`, `RELATIVE_AREA_PERC` | Procento z plochy EVL, respektive z celostátní plochy daného habitatu. |
| `W_AREA_*`, `PASEKY_AREA_*`, `DEGRAD_AREA_*` | Plochy a procenta pro DG nebo RB rovné W, pro paseky a pro jejich součet. |
| `PERC_0`, `PERC_1`, `PERC_2`, `DATE_*` | Podíly podle `ROK_AKT.y` (0, 1–2012, 2013–2025) a minimum, maximum, průměr a medián data mapování. Před použitím novějších mapování ověřte pevnou horní mez 2025. |

### Druhové indikátory

`stanoviste_druhy()` vybírá nálezy prostorově nad cílovými segmenty. Při nekladné nebo chybějící celkové ploše vrátí chybějící druhové hodnoty.

- **Červený seznam.** `RED_LIST` je čtyřnásobek počtu unikátních druhů dělený přirozeným logaritmem celkové plochy v m², nejvýše 10. Bez segmentu s `FSB_EVAL != "X"` je výsledek `NA`. Seznam je v `RED_LIST_SPECIES`.
- **Invazní druhy.** Pro `6510` a `T1.1` se vynechá *Arrhenatherum elatius*. Výstup tvoří `INVASIVE` a `INVASIVE_LIST`.
- **Expanzní druhy.** Před průnikem se ponechají pouze pokryvnosti `POKRYVN` 3, 4 a 5. Výstup tvoří `EXPANSIVE` a `EXPANSIVE_LIST`.

Pro poslední dvě skupiny musí datum začátku nálezu `DATUM_OD` dosáhnout alespoň data mapování segmentu `DATUM`. Za každou dvojici `VMB_OBJECTID × DRUH` se nejprve vybere nejnovější záznam a až poté se uplatní `NEGATIVNI == 0`. Novější negativní záznam tedy potlačí starší pozitivní nález. Do procenta zasažené plochy vstupuje plocha objektu jen jednou, i při nálezu několika druhů. Ukazatel vyjadřuje podíl plochy segmentů s nálezem, nikoli odhad pokryvnosti druhu.

### Minimiareál a mozaika

`stanoviste_prostor()` pracuje v metrickém souřadnicovém systému.

- **Minimiareál.** Vynechá segmenty s W v DG nebo RB. Pomocí `sf::st_is_within_distance(..., dist = 50)` spojí segmenty vzdálené nejvýše 50 m včetně řetězců sousedů. Skupina splní minimum při součtu vážených ploch alespoň rovném prahu. Biotopové výjimky v m² jsou V6 500, M2.2 1 000, M3 2 000, M2.1 a M2.3 7 000, M4.2 300 a M4.3 500. Jinak se hledá hodnota pro biotop a následně habitat. Z použitelných prahů přítomných biotopů se vezme maximum. `MINIMIAREAL_HODNOTA` udává práh v ha, `MINIMIAREAL_JADRA` počet vyhovujících skupin a `MINIMIAREAL` jejich procento z celkové plochy stanoviště.
- **Vnitřní mozaika.** `MOZAIKA_VNITRNI` je 100 minus procento plochy cílových segmentů s výskytem X v `BIOTOP_SEZ`.
- **Vnější mozaika.** Hranice se odvodí až po sjednocení cílových ploch se známým `FSB_EVAL` odlišným od X. V okolí do 500 m se vyloučí chybějící FSB, X, `-`, `-1`, stejný habitat a vlastní identifikátory segmentů. Přírodní soused s `HABITAT = NA` zůstává. Sjednocení sousedů brání opakovanému zápočtu téhož kontaktu. `MOZAIKA_VNEJSI` je 100 × délka kontaktu s přírodními sousedy / (celkový obvod − délka souběhu se státní hranicí). Výsledek je omezen na 0–100 %. Bez známého obvodu je `NA`.
- **Výběr výsledku.** `PERC_SPAT` udává procento plochy s dostupným `FSB_EVAL` odlišným od X. Při alespoň 25 % se do `MOZAIKA_FIN` převezme vnější mozaika, pod touto mezí vnitřní. Při neznámém podílu je výsledek `NA`.

#### Jednotky minimiareálu a kontrola výpočtu

| Krok | Jednotka | Příklad pro `9130` (L5.1) |
|---|---|---:|
| [Zdrojová tabulka](../../Data/Input/minimisize.csv) | m² | 400 000 |
| [Konfigurace](../00_config/03_n2k_data_stanoviste.R) vybere maximum za habitat a vydělí ho 10 000 | ha | 40 |
| `tables$minimisize` a vstup pro `stanoviste_hodnoceni()` | ha | 40 |
| `stanoviste_eval()` po opravě vynásobí hodnotu 10 000 pouze při předání do [stanoviste_prostor()](functions/FUN_stanoviste_prostor.R) | m² | 400 000 |
| Výstup `MINIMIAREAL_HODNOTA` | ha | 40 |

**Převod proveďte jen jednou.** Při běhu přes opravený orchestrátor ponechte vstupní tabulku v ha. Při přímém volání `stanoviste_prostor()` použijte kopii v m² jako v příkladu výše. Hodnoty přímo ze zdrojového CSV a pevné biotopové výjimky už jsou v m².

[Regresní test](../../tests/skripty/TEST_minimiareal_jednotky.R) porovnává výstup orchestrátoru s přímým výpočtem nad prahem ze zdrojového CSV. Používá skutečný výraz z konfigurace a syntetické segmenty se 100% zastoupením. Nepotřebuje přístup do sítě AOPK. Spusťte ho z kořene projektu ve verzi, která obsahuje test i opravu.

```r
base::source("tests/skripty/TEST_minimiareal_jednotky.R", encoding = "UTF-8")
```

| Plocha jediného segmentu | Očekávaný počet jader | Očekávaný podíl |
|---:|---:|---:|
| 39 m² | 0 | 0 % |
| 40 m² | 0 | 0 % |
| 39,96 ha | 0 | 0 % |
| 40 ha | 1 | 100 % |
| 40,04 ha | 1 | 100 % |

Při ověření opravy na MetaCentru prošlo všech deset porovnání (pět ploch pro každou cestu). Obě cesty vrátily práh 40 ha. Před opravou předával orchestrátor hodnotu 40 v ha jako 40 m² a vykazoval práh 0,004 ha. Proto už jediný segment o 40 m² chybně vytvořil jádro.

## Hodnocení a trend

### Od parametrů k výslednému stavu

`stanoviste_get_hodnoceni_inputs()` připraví limity, minimální rozlohy, kontext EVL (`oop`, `pracoviste`), seznam SDO II a číselníky pro export. `stanoviste_hodnoceni()` pracuje se širokou tabulkou. Celkový stav určují **rozloha a kvalita**. Ostatní indikátory pomáhají výsledek interpretovat.

Funkce nejprve určí zdroj a potom použitý limit. Záleží na pořadí pravidel pro expertní hodnoty, SDF, VMB, SDO II, příslušný OOP a minimiareál. Například pro zdroj `MINIMI` použije u kvality hranici 2 a u rozlohy minimální výměru, pokud se neuplatní dřívější výjimka. Pro `CZ0514672` má rozloha zvláštní pravidlo zaokrouhlení dolů na dvě desetinná místa. Konkrétní rozhodnutí dohledáte v `detail`, nikoli pouze v původní tabulce limitů.

| Indikátor | Dobrý stav | Dobrý stav s výchozí tolerancí |
|---|---|---|
| Rozloha | hodnota ≥ limit | nenulová hodnota × 1,05 ≥ limit |
| Kvalita | hodnota ≤ limit | hodnota × 0,95 ≤ limit |

Chybějící limit znamená `nehodnocen`. Při známém limitu se chybějící kvalita hodnotí jako špatná. Souhrn počítá dobré indikátory s vynecháním `NA`. Dva znamenají `dobrý`, jeden `zhoršený` a nula `špatný`. Proto při chybějícím limitu zkontrolujte i dílčí stavy. Kódy `91T0`, `3140`, `3130` a `8310` mají ve výchozím nastavení celkový stav `nehodnocen`. Varianty `*_TOLER` zůstávají vedle běžného hodnocení.

```r
# Navazuje na dávku parametrů. Prostorové operace se neopakují.
base::stopifnot(base::all(batch$log$status == "ok"))
a <- stanoviste_hodnoceni_inputs
stav <- stanoviste_hodnoceni(
  results = batch$results, limits = a$limits, minimisize = a$minimisize,
  site_context = a$site_context, sdo_ii_sites = a$sdo_ii_sites,
  return_detail = TRUE
)
base::print(stav$detail)
dplyr::select(stav$result, SITECODE, HABITAT_CODE,
              CELKOVE_HODNOCENI, CELKOVE_HODNOCENI_TOLER)
```

### Porovnání období

`stanoviste_load_previous()` čte široké CSV se středníkem, standardně ve Windows-1250, z disku nebo URL včetně odkazu GitHub `blob`. Vyžaduje oba klíče, `ROZLOHA` a `KVALITA`. Opraví některé chybné zápisy `91E0`, chybějící historickou rozlohu přepíše na nulu a odmítne rozdílné řádky se stejným klíčem. Zkontrolujte, zda nula ve vašich datech skutečně vyjadřuje absenci.

`stanoviste_trend_workflow()` přijímá právě jeden historický vstup, objekt `previous_results` nebo cestu `previous_source`. Pokud chybí trojice `CELKOVE_HODNOCENI`, `ROZLOHA_STAV` a `KVALITA_STAV`, příslušné období nejprve vyhodnotí s dodanými limity. U již vyhodnocených dat ponechá původní stavy. V hlavním workflow se při `calculate_trend = NULL` trend zapne dodáním historie.

```r
# Nahraďte cestu skutečným archivem předchozího období.
archiv <- "Outputs/Data/stanoviste/results_habitats_24_20250806.csv"
minule <- stanoviste_load_previous(source = archiv)
porovnani <- stanoviste_trend_workflow(
  current_results = stav$result, previous_results = minule,
  limits = a$limits, minimisize = a$minimisize,
  site_context = a$site_context, sdo_ii_sites = a$sdo_ii_sites,
  return_components = TRUE
)
base::print(porovnani$trend_detail)

# Alternativa pro nový výpočet včetně trendu a exportu.
cele <- run_stanoviste_workflow(
  targets = davka, previous_source = archiv, calculate_trend = TRUE,
  period_id = "26", assessment_year = 2026L,
  parallel = TRUE, workers = 2L, parallel_plan = "multisession",
  output_dir = "Outputs/Test/HOST_26", write_results = TRUE,
  overwrite = FALSE, return_components = TRUE
)
base::print(cele$export)
```

`stanoviste_trend()` porovnává společné indikátory obou období. Shoda nebo změna včetně ±5 % předchozí hodnoty znamená stabilitu. Mimo toleranci je růst rozlohy zlepšením, růst číselné kvality zhoršením. Například změna z 10 na 10,5 ha je stabilní, pokles číselné hodnoty kvality z 2,0 na 1,8 znamená zlepšení. U ostatních změn mimo toleranci, chybějících hodnot a `TREND_CELKOVE_HODNOCENI` se směr nevyplní. Detail zahrnuje i nespárované klíče, finální tabulka vychází z aktuálních řádků.

## Export a kontroly

`paseky_export()` zapíše do `Outputs/Data/stanoviste/paseky` soubory `paseky_results_YYYYMMDD.csv`, `paseky_results_latest.csv`, `paseky_log_YYYYMMDD.csv` a `paseky_selected_pairs_YYYYMMDD.csv`. Datum řídí `calculation_date`. Při chybách brání exportu výchozí `allow_partial_export = FALSE`. I bezchybný běh nad malou podmnožinou je z pohledu funkce úplný.

Pro oddělený archiv použijte vlastní `output_dir`. Vstupní skript stanovišť tuto změnu automaticky nepřebírá. Po načtení funkcí z `RUN_stanoviste.R` lze pro vlastní cestu použít níže uvedený postup. Původní `config_env` se využije znovu. Předem ověřte existenci cesty, aby nedošlo k načtení náhradních dat.

```r
soubor <- "Outputs/Test/paseky/paseky_results_latest.csv"
base::stopifnot(base::file.exists(soubor))
jine <- load_stanoviste_inputs(
  repo_root = repo_root, paseky_file = soubor,
  config_env = stanoviste_inputs$config_env,
  keep_config_env = TRUE, vmb_by_site = TRUE
)
jine_cile <- dplyr::distinct(jine$tables$paseky, SITECODE, HABITAT_CODE)
z_archivu <- stanoviste_batch(
  targets = jine_cile, data = jine$data, tables = jine$tables,
  parallel = FALSE, stop_on_error = TRUE
)
```

`stanoviste_export()` ve výchozím adresáři `Outputs/Data/stanoviste` vrací přehled zapsaných souborů. `period_id` označuje období v pracovních souborech, `assessment_year` rok systémového exportu. Obě hodnoty nastavte při zpětném výpočtu explicitně. Datum zápisu je samostatný údaj.

| Soubor | Použití |
|---|---|
| `results_habitats_<období>_<datum>.csv` | Surové hodnoty v širokém tvaru, doporučený archiv pro příští trend |
| `results_habitats_long_<období>_<datum>.csv` | Dlouhý tvar surových hodnot |
| Stejný základ širokého souboru s `_evaluated`, `_final` a `_final_long` | Hodnocení, finální výsledek s případným trendem a jeho dlouhý tvar |
| Přípona `_batch_log.csv` | Stav a případná chyba každé kombinace |
| `stanoviste_<datum>.xlsx` | Přehled pro kontrolu v tabulkovém procesoru |
| `n2k_stanoviste_<rok>_<datum>_Windows-1250.csv` a `_UTF-8_part<N>.csv` | Systémové výstupy, UTF-8 standardně po 10 000 řádcích |

Systémový export mapuje indikátory na `ind_id` a vynechá ty bez identifikátoru. Kódy stavů jsou dobrý 11, zhoršený 12, špatný 13, neznámý 1 a nehodnocen 8. Trend má kódy zlepšující se 2, stabilní 3 a zhoršující se 4. Pro další analýzu zachovejte i širokou tabulku.

**Před převzetím výsledků** porovnejte klíče proti zadání v obou směrech, zkontrolujte duplicity, chyby a zdroje limitů. `stop_on_error = FALSE` může vést k pokračování jen s úspěšnými řádky. Při `write_results = FALSE` je položka `export` prázdná. Bez trendu se `result` shoduje s `evaluated`.

```r
klice <- base::c("SITECODE", "HABITAT_CODE")
base::stopifnot(
  base::all(cele$batch_log$status == "ok"),
  base::anyDuplicated(cele$result[klice]) == 0L,
  base::nrow(dplyr::anti_join(davka, cele$result, by = klice)) == 0L,
  base::nrow(dplyr::anti_join(cele$result, davka, by = klice)) == 0L
)
dplyr::filter(cele$evaluated, base::is.na(ROZLOHA_LIMIT) | base::is.na(KVALITA_LIMIT))
```

## Přehled skriptů

Odkazy vedou přímo na zdrojové soubory. Starší samostatné skripty `n2k_*` a `11_n2k_stanoviste_klic.R` ve složce stanovišť se při tomto postupu nespouštějí.

| Část | Skript | Hlavní úloha |
|---|---|---|
| Konfigurace | [00_n2k_config.R](../00_config/00_n2k_config.R) | Balíčky, rok, číselníky, vrstvy území a cesty |
| Konfigurace | [02_n2k_data_druhy.R](../00_config/02_n2k_data_druhy.R) | Druhová část konfigurace načítaná skriptem stanovišť |
| Konfigurace | [03_n2k_data_stanoviste.R](../00_config/03_n2k_data_stanoviste.R) | Předměty ochrany, hranice, minimiareály, plochy a tři druhové exporty |
| Konfigurace | [make_wkt_site.R](../00_config/make_wkt_site.R) | `make_wkt_site()` vytváří rozšířenou obálku v S-JTSK |
| Konfigurace | [load_vmb.R](../00_config/load_vmb.R) | `load_vmb()` vybírá geometrii a atributy podle generace a obálky |
| Paseky | [RUN_paseky.R](RUN_paseky.R) | `get_paseky_inputs()`, `run_paseky_once()` a `run_paseky_workflow()` řídí vstupy, výpočet a zápis |
| Paseky | [paseky_load_inputs.R](paseky/paseky_load_inputs.R) | `load_paseky_inputs()` připraví EVL, cíle a funkce pro čtení VMB |
| Paseky | [paseky_input_validator.R](paseky/paseky_input_validator.R) | `paseky_validate_inputs()` ověřuje klíče a dostupnost EVL |
| Paseky | [paseky_load_site.R](paseky/paseky_load_site.R) | `load_paseky_site()` vrací čtyři role vrstev ze tří generací VMB |
| Paseky | [FUN_paseky_batch.R](functions/FUN_paseky_batch.R) | `paseky_batch()` rozdělí práci podle EVL a spojí výsledky s logem |
| Paseky | [FUN_stanoviste_paseky.R](functions/FUN_stanoviste_paseky.R) | `stanoviste_paseky()` rozliší les a vybere pár za okrsek |
| Paseky | [FUN_paseky_spat.R](functions/FUN_paseky_spat.R) | `paseky_spat()` počítá průniky, vážené plochy a příznaky pasek a holin |
| Paseky | [FUN_paseky_sum.R](functions/FUN_paseky_sum.R) | `paseky_sum()` sčítá hektary a počítá různé segmenty |
| Paseky | [paseky_export.R](paseky/paseky_export.R) | `paseky_export()` ukládá archiv, aktuální tabulku, log a vybrané páry |
| Paseky | [FUN_paseky_select_pairs.R](functions/FUN_paseky_select_pairs.R) | Starší výběr podle metadat, mimo aktivní běh |
| Stanoviště | [RUN_stanoviste.R](RUN_stanoviste.R) | `run_stanoviste_once()`, `run_stanoviste_batch()` a `run_stanoviste_workflow()` zpřístupní tři úrovně výpočtu |
| Stanoviště | [stanoviste_load_inputs.R](orchestrator/stanoviste_load_inputs.R) | `load_stanoviste_inputs()` sestaví data, tabulky a manifest, sjednotí sloupce |
| Stanoviště | [stanoviste_input_validator.R](orchestrator/stanoviste_input_validator.R) | `stanoviste_validate_inputs()` kontroluje funkce, sloupce, lokalitu a řádek pasek |
| Stanoviště | [FUN_stanoviste_batch.R](functions/FUN_stanoviste_batch.R) | `stanoviste_species_subset()` filtruje body pro dávku, `stanoviste_batch()` řídí zpracování EVL |
| Stanoviště | [stanoviste_central_orchestrator.R](orchestrator/stanoviste_central_orchestrator.R) | `stanoviste_site_data()`, `stanoviste_vmb_target()` a `stanoviste_eval()` připraví výřez, spustí a spojí bloky |
| Stanoviště | [FUN_stanoviste_klicove_parametry.R](functions/FUN_stanoviste_klicove_parametry.R) | `stanoviste_klic()` počítá výměry, kvalitu a charakteristiky mapování |
| Stanoviště | [FUN_stanoviste_druhy.R](functions/FUN_stanoviste_druhy.R) | `stanoviste_druhy()` vyhodnotí nálezy a sestaví seznamy druhů |
| Stanoviště | [FUN_stanoviste_prostor.R](functions/FUN_stanoviste_prostor.R) | `stanoviste_prostor()` počítá minimiareál, jádra a mozaiku |
| Hodnocení | [stanoviste_hodnoceni_inputs.R](orchestrator/stanoviste_hodnoceni_inputs.R) | `stanoviste_get_hodnoceni_inputs()` připraví limity, kontext EVL a číselníky |
| Hodnocení | [FUN_stanoviste_hodnoceni.R](functions/FUN_stanoviste_hodnoceni.R) | `stanoviste_hodnoceni()` určí dílčí a celkový stav včetně tolerance |
| Hodnocení | [FUN_stanoviste_load_previous.R](functions/FUN_stanoviste_load_previous.R) | `stanoviste_load_previous()` načte a normalizuje historický soubor |
| Hodnocení | [stanoviste_trend_workflow.R](orchestrator/stanoviste_trend_workflow.R) | `stanoviste_trend_workflow()` připraví obě období a doplní chybějící hodnocení |
| Hodnocení | [FUN_stanoviste_trend.R](functions/FUN_stanoviste_trend.R) | `stanoviste_trend()` porovná společné indikátory |
| Hodnocení | [stanoviste_export.R](io/stanoviste_export.R) | `stanoviste_export()` uloží pracovní i systémové výstupy |
| Testy | [TEST_paseky_vmb_site.R](../../tests/skripty/TEST_paseky_vmb_site.R) | Výřezy VMB pro paseky |
| Testy | [TEST_minimiareal_jednotky.R](../../tests/skripty/TEST_minimiareal_jednotky.R) | Kontrola jednotek, počtu jader a podílu plochy na obou stranách prahu pro `9130` |
| Testy | [TEST_stanoviste_vmb_site.R](../../tests/skripty/TEST_stanoviste_vmb_site.R) | Příprava VMB pro stanoviště |
| Testy | [TEST_NDOP_filtr_druhu.R](../../tests/skripty/TEST_NDOP_filtr_druhu.R) | Předvýběr NDOP a předání bodů procesům na syntetických datech |
| Testy | [TEST_stanoviste_trend_regression.R](../../tests/skripty/TEST_stanoviste_trend_regression.R) | Regresní kontrola porovnání období |
| Testy | [TEST_stanoviste_export_regression.R](../../tests/skripty/TEST_stanoviste_export_regression.R) | Regresní kontrola exportních formátů |

## Limitace

### Paměť a doba výpočtu

VMB se čte po lokalitách, ale druhové exporty se nejprve celé načtou do hlavního procesu. Předfiltr NDOP zmenšuje objem dat předávaných procesům až po tomto kroku. Při celorepublikové dávce mohou obálky dohromady obsahovat většinu nálezů. Každý proces pak dostane téměř celou sadu. Zmenšení dávky pomůže omezit objem předávaných bodů, neodstraní paměťovou špičku při prvním importu.

Následující hodnoty pocházejí z dřívějších zkušebních běhů na MetaCentru před zavedením společného předfiltru NDOP. Jde o orientační měření různých úloh. Nelze z nich odvodit zrychlení mezi počty procesů ani garantované minimum paměti pro aktuální verzi.

| Test a fáze | Procesy pro výpočet | Špička PSS | Špička RSS | Čas | Výsledek |
|---|---:|---:|---:|---:|---|
| `TEST_VMB_parallel`, paseky, 17 dvojic | 2 | 6,40 GiB | 12,21 GiB | 553 s | Dokončený opakovaný běh |
| `TEST_VMB_12_EVL_stanoviste_z_exportu`, stanoviště z uložených pasek, 12 EVL | 3 | 15,86 GiB | 22,91 GiB | 579 s | Ukončeno chybou při práci s kódy habitatů. Čas a špičky platí jen do chyby. |

PSS rozděluje sdílenou paměť mezi procesy poměrně. Součet RSS započítá stejné sdílené stránky vícekrát. Při měření na Linuxu sledujte hlavní proces i potomky a zaznamenejte také návratový kód. Při čtení `/proc/<pid>/smaps_rollup` může proces mezitím skončit. Chybějící vzorek nepovažujte za nulovou spotřebu.

Pro počítač s 8 nebo 16 GB začněte sekvenčně na jedné reprezentativní EVL. Změřte zvlášť načtení konfigurace, paseky a stanoviště. Vyzkoušejte i velkou členitou EVL. Další proces přidejte až podle naměřené rezervy. Při nedostatku paměti spusťte obě fáze v oddělených relacích, předejte datovaný export a vypněte `return_components`. Pokud selže už import druhových dat, omezení počtu procesů tuto část nevyřeší.

### Interpretace a reprodukovatelnost

- U výsledků vypočtených před opravou jednotek přepočítejte `MINIMIAREAL`, `MINIMIAREAL_JADRA` a `MINIMIAREAL_HODNOTA` pro habitaty využívající práh z konfigurace. Pouhé přenásobení vykázaného prahu neopraví výběr jader. Při porovnání období použijte stejnou opravu pro obě období.
- Vnější mozaika vyžaduje skutečný liniový překryv hranic. Posun mezi EVL, VMB a linií ČR může zkrátit započtený státní úsek. Přesah obálky 500 m tento nesoulad neopraví.
- Ukládejte commit, datum a verze zdrojů, rozsah dostupných nálezů, seznam cílů, výstup `base::sessionInfo()`, nastavení procesů a oba logy. Před vyhodnocením trendu odlište změnu mapování, metodiky nebo přístupových práv od změny stavu v území.

## Napojení na raopkdata

Navržený postup počítá s tím, že `raopkdata` zajistí získání a aktualizaci dat do místní cache. HOST bude pracovat s konkrétní uloženou verzí. Jde o plán dalšího vývoje. Podobu souborů, dostupné vrstvy a možnosti čtení výřezů je ještě potřeba ověřit v síti AOPK.

1. **Ověřit dostupnost.** Na oprávněném účtu zjistit, které generace VMB, nálezy NDOP, hranice, limity a číselníky lze získat. Zapsat formát, vrstvy, názvy a typy sloupců, CRS, datum aktualizace, oprávnění a způsob obnovy cache. U nedostupných zdrojů zachovat lokální vstup.
2. **Oddělit stažení od výpočtu.** Připravit cache jednou před spuštěním procesů. Do manifestu uložit cestu, identifikátor verze, datum a rozsah dat. Procesům předat cesty pro čtení. Citlivé nálezy i přístupové údaje ponechat mimo Git.
3. **Zachovat rozhraní HOST.** V `R/00_config` namapovat zdroje na současné objekty `data` a `tables`. Ověřit textové kódy, identifikátory segmentů, zastoupení, jednotky ploch, data mapování, `DATUM_OD`, `NEGATIVNI` a `POKRYVN`. U VMB zachovat lokální čtení geometrií i odpovídajících atributů. Odstranit závislost načítání VMB na historických CSV pasek, jakmile bude jejich náhrada ověřena.
4. **Omezit čtení NDOP už na disku.** Ověřit prostorový filtr nad cache. Pokud formát výřezy nepodporuje, zvážit jednorázovou přípravu lokální vrstvy s prostorovým indexem. Body číst pro jednotlivou EVL nebo malou dávku a ponechat přesný průnik i časový filtr v `stanoviste_druhy()`. Načítání všech tří CSV v `03_n2k_data_stanoviste.R` je třeba oddělit od společné přípravy pasek.
5. **Porovnat obě datové cesty.** Pro stejné verze dat a oprávnění ověřit počty a identifikátory bodů i segmentů, vybrané páry, výměry, seznamy druhů, stavy a exporty. Zařadit lesní i nelesní cíle, vícedílnou a příhraniční EVL, překryvy obálek a `91E0`. Opakovat sekvenčně a se dvěma i třemi procesy. Zaznamenat PSS, RSS a čas zvlášť při vytváření cache a při opakovaném čtení.

Za ověřené lze napojení považovat po vysvětlení všech rozdílů ve výsledcích a po úspěšném opakování běhu ze stejné uložené verze bez nového stahování.
