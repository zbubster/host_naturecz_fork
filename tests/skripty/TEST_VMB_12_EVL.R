# Spustit pomocí base::source() z kořene repozitáře.
base::local({
  base::source("tests/skripty/vmb_benchmark_helpers.R", local = TRUE)
  # Všechny stanovištní předměty vybraných EVL z listu Předmětolokality (2/2025).
  sites <- base::list(
    CZ0214004 = base::c("2330", "6510", "9170", "9190"),  # Černý Orel
    CZ0214009 = base::c("3150", "6430", "6440", "6510", "91F0"),  # Libické luhy
    CZ0214041 = base::c("6410", "6430", "6510", "91E0"),  # Niva Kotelského potoka
    CZ0214044 = base::c("6410", "6510", "9170", "9190"),  # Kersko
    CZ0314641 = base::c("6410", "6430", "6510", "7140", "91E0"),  # Zlatý potok v Pošumaví
    CZ0323159 = base::c("3270", "6510", "9170", "9180"),  # Plzeň - Zábělá
    CZ0410021 = base::c("3160", "6510", "7140", "9410", "91D0"),  # Nadlesí
    CZ0420500 = base::c("6230", "6510", "8220", "9110", "9180"),  # Libouchecké bučiny
    CZ0510508 = base::c("4030", "6510", "8150", "8220", "9110"),  # Klíč
    CZ0520009 = base::c("6410", "6510", "9170"),  # Perna
    CZ0520022 = base::c("3150", "6410", "6510", "7230", "9170"),  # Miletínská bažantnice
    CZ0520507 = base::c("6510", "8210", "9130", "9180")  # Kozínek
  )
  targets <- base::data.frame(
    SITECODE = base::rep(base::names(sites), base::lengths(sites)),
    HABITAT_CODE = base::unlist(sites, use.names = FALSE)
  )
  run_vmb_benchmark(base::list(base::list(workers = 3L, targets = targets)), "EVL12_")
})
