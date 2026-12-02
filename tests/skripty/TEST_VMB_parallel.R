# Spustit pomocí base::source() z kořene repozitáře.
base::local({
  base::source("tests/skripty/vmb_benchmark_helpers.R", local = TRUE)
  # Stanovištní předměty ochrany z listu Předmětolokality (únor 2025).
  sites <- base::list(
    CZ0414127 = base::c("3150", "5130", "6210", "6230", "6430", "6510", "8230", "8310", "9130", "9180", "40A0", "91E0", "91I0"),
    CZ0520178 = base::c("6510", "9110", "9130", "91E0"),
    CZ0530033 = base::c("6210", "6510", "9110", "9130")
  )
  scenarios <- base::lapply(2:3, function(workers) {
    selected <- sites[base::seq_len(workers)]
    base::list(workers = workers, targets = base::data.frame(
      SITECODE = base::rep(base::names(selected), base::lengths(selected)),
      HABITAT_CODE = base::unlist(selected, use.names = FALSE)
    ))
  })
  run_vmb_benchmark(scenarios, "run_R_")
})
