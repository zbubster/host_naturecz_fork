"""Linux: python3 tests/skripty/TEST_VMB_parallel.py (z kořene repozitáře).

Každý scénář spustí nejprve paseky a pak stanoviště s jejich čerstvým CSV.
peak_pss_gib je maximum součtu PSS všech současně běžících procesů fáze
při vzorkování po přibližně 0,25 s. Sdílené stránky přispívají poměrně.
Zahrnuje načtení konfigurace, výpočet a export. Výstupy každého běhu mají vlastní adresář.
"""
import csv
import os
from pathlib import Path
import shutil
import signal
import subprocess
import sys
import tempfile
import time

# List Předmětolokality, seznam_predmetolokalit_Natura2000_2_2025.xlsx.
# Řádky EVL / stanoviště, sloupec Kód SDF. Pořadí lokalit určuje oba scénáře.
SITES = {
    "CZ0414127": "3150 5130 6210 6230 6430 6510 8230 8310 9130 9180 40A0 91E0 91I0",  # Hradiště
    "CZ0520178": "6510 9110 9130 91E0",  # Březinka
    "CZ0530033": "6210 6510 9110 9130",  # Bohdalov
}
STAGE_SCRIPT = Path(__file__).with_name("TEST_VMB_parallel_stage.R").resolve()


def session_pss(session_id):
    """Součet PSS [KiB] pro samostatnou linuxovou session spuštěnou pro jednu fázi."""
    total = 0
    count = 0
    for proc in Path("/proc").iterdir():
        if not proc.name.isdecimal():
            continue
        try:
            # Pole za názvem procesu jsou stav, PPID, skupina, session, ...
            fields = (proc / "stat").read_text().rsplit(")", 1)[1].split()
            if int(fields[3]) != session_id or fields[0] == "Z":
                continue
            with (proc / "smaps_rollup").open() as rollup:
                for line in rollup:
                    if line.startswith("Pss:"):
                        total += int(line.split()[1])
                        count += 1
                        break
        except (FileNotFoundError, ProcessLookupError):
            continue  # Worker mezitím skončil.
    return total, count


def measure(command, env, log_path):
    peak = samples = max_processes = 0
    started = time.monotonic()
    with log_path.open("w") as log:
        proc = subprocess.Popen(command, env=env, start_new_session=True,
                                stdout=log, stderr=subprocess.STDOUT)
        try:
            while proc.poll() is None:
                pss, count = session_pss(proc.pid)
                if count:
                    samples += 1
                    peak = max(peak, pss)
                    max_processes = max(max_processes, count)
                time.sleep(0.25)
        finally:
            if proc.poll() is None:
                os.killpg(proc.pid, signal.SIGKILL)
                proc.wait()
    return (proc.returncode, round(time.monotonic() - started, 2),
            round(peak / 1024**2, 4) if samples else None, samples, max_processes)


def main():
    if not Path("/proc/self/smaps_rollup").is_file() or not shutil.which("taskset"):
        sys.exit("Test vyžaduje Linux s /proc/*/smaps_rollup a taskset.")
    if not shutil.which("Rscript") or not Path("R/01_stanoviste/RUN_paseky.R").is_file():
        sys.exit("Spusťte test z kořene repozitáře v prostředí s Rscript a vstupy HOST.")
    cpus = sorted(os.sched_getaffinity(0))
    if len(cpus) < 3:
        sys.exit("Pro druhý scénář přidělte úloze alespoň tři CPU.")
    parent = Path("Outputs/Test/VMB_parallel").resolve()
    parent.mkdir(parents=True, exist_ok=True)
    root = Path(tempfile.mkdtemp(prefix="run_", dir=parent))
    print("Výsledky:", root, flush=True)
    failed = False
    with (root / "ram_summary.csv").open("w", newline="") as stream:
        summary = csv.writer(stream)
        summary.writerow(["workers", "sites", "targets", "stage", "exit_code", "seconds",
                          "peak_pss_gib", "samples", "max_processes"])
        for workers in (2, 3):
            sites = list(SITES)[:workers]
            targets = [(site, hab) for site in sites for hab in SITES[site].split()]
            folder = root / f"workers_{workers}"
            folder.mkdir()
            with (folder / "targets.csv").open("w", newline="") as f:
                csv.writer(f).writerows([("SITECODE", "HABITAT_CODE"), *targets])
            for stage in ("paseky", "stanoviste"):
                print(f"{workers} CPU, {stage}, {len(targets)} kombinací", flush=True)
                env = dict(os.environ, HOST_TEST_WORKERS=str(workers), HOST_TEST_STAGE=stage,
                           HOST_TEST_OUTPUT=str(folder), OMP_NUM_THREADS="1",
                           OPENBLAS_NUM_THREADS="1", MKL_NUM_THREADS="1")
                mask = ",".join(map(str, cpus[:workers]))
                stats = measure(["taskset", "-c", mask, "Rscript", "--vanilla", str(STAGE_SCRIPT)],
                                env, folder / f"{stage}.log")
                summary.writerow([workers, len(sites), len(targets), stage, *stats])
                stream.flush()
                print(f"{stage}: peak PSS {stats[2]} GiB, návratový kód {stats[0]}", flush=True)
                if stats[0] or not stats[3]:
                    failed = True
                    print("Podrobnosti:", folder / f"{stage}.log", flush=True)
                    break
    print("Souhrn:", root / "ram_summary.csv", flush=True)
    return int(failed)


if __name__ == "__main__":
    sys.exit(main())
