"""Pecos test of a SWAT+ executable (added 2026-11-23, see patch 0004 of the mf6swatp repo).

Runs the Pecos model (SWAT+ alone, 1 year, about 1.5 min) with the executable and compares the annual-average text outputs with the
reference made with a good build (Linux gfortran 16). The Pecos soils.sol has two soils (S497, S498) with a semicolon in the unquoted
texture text; libgfortran 13.3 and 14.2 read them wrongly and the basin numbers change (surq_gen 89.750 instead of 89.503 mm). With
the semicolon fix of the mf6swatp source every compiler has to reproduce the reference.

usage:  python pecos_test.py EXE DATA_DIR [WORK_DIR]
  EXE       the SWAT+ executable
  DATA_DIR  folder with  inputs/  (the model input files)  and  reference/  (the reference *_aa.txt files)
  WORK_DIR  where the model is run (default: pecos_test_run); the folder is removed first
Environment variable EXTRA_DLL_DIRS (optional): folders added to PATH for the run (Windows ifx runtime DLLs).
Exit code 0 = finished and all numbers agree with the reference.
"""
import math
import os
import shutil
import subprocess
import sys
import time

RTOL = 2e-3  # relative tolerance; the files print 3 to 6 significant digits, other compilers/OS may differ in the last digits
ATOL = 2e-3


def numbers(path):
    out = []
    with open(path, "rb") as f:
        raw = f.read().replace(b"\r\n", b"\n").decode(errors="replace")
    for line in raw.splitlines():
        for tok in line.split():
            try:
                out.append(float(tok))
            except ValueError:
                out.append(None)  # text (header, names)
    return out


def main():
    if len(sys.argv) < 3:
        sys.exit(__doc__)
    exe, data = os.path.abspath(sys.argv[1]), os.path.abspath(sys.argv[2])
    work = os.path.abspath(sys.argv[3] if len(sys.argv) > 3 else "pecos_test_run")
    inputs, reference = os.path.join(data, "inputs"), os.path.join(data, "reference")
    if os.path.isdir(work):
        shutil.rmtree(work)
    shutil.copytree(inputs, work)
    target = os.path.join(work, "swatplus.exe")
    shutil.copy(exe, target)
    for f in os.listdir(os.path.dirname(exe)):  # DLLs next to the executable (Windows)
        if f.lower().endswith(".dll"):
            shutil.copy(os.path.join(os.path.dirname(exe), f), work)
    env = dict(os.environ)
    extra = os.environ.get("EXTRA_DLL_DIRS", "")
    if extra:
        env["PATH"] = extra + os.pathsep + env.get("PATH", "")

    t0 = time.time()
    with open(os.path.join(work, "run.log"), "w") as log:
        rc = subprocess.run([target], cwd=work, env=env, stdout=log, stderr=subprocess.STDOUT, timeout=3000).returncode
    text = open(os.path.join(work, "run.log"), errors="replace").read()
    print(f"run time {time.time() - t0:.0f} s, exit code {rc}")
    if rc != 0 or "Execution successfully completed" not in text:
        print("the run did not finish; last lines of run.log:")
        print("\n".join(text.splitlines()[-30:]))
        return 1
    sim = os.path.join(work, "simulation.out")
    if os.path.isfile(sim):
        print("simulation.out:", " | ".join(l.strip() for l in open(sim, errors="replace").read().splitlines()[:6] if l.strip())[:300])

    bad = 0
    names = sorted(n for n in os.listdir(reference) if n.endswith(".txt"))
    for n in names:
        p = os.path.join(work, n)
        if not os.path.isfile(p):
            print(f"MISSING    {n}")
            bad += 1
            continue
        a, b = numbers(os.path.join(reference, n)), numbers(p)
        if len(a) != len(b):
            print(f"DIFFERENT  {n}: {len(a)} reference tokens, {len(b)} in the run")
            bad += 1
            continue
        nd, nan, worst = 0, 0, 0.0
        for x, y in zip(a, b):
            if x is None or y is None:
                continue
            if math.isnan(y):
                nan += 1
                continue
            d = abs(x - y)
            if d > ATOL + RTOL * max(abs(x), abs(y)):
                nd += 1
                worst = max(worst, d / max(abs(x), abs(y), 1e-12))
        if nd or nan:
            print(f"DIFFERENT  {n}: {nd} numbers differ (largest relative difference {worst:.3g}), {nan} NaN")
            bad += 1
        else:
            print(f"same       {n}")
    print(f"{len(names) - bad} of {len(names)} reference files agree")
    if bad:
        print("PECOS TEST FAILED")
        return 1
    print("PECOS TEST PASSED")
    return 0


if __name__ == "__main__":
    sys.exit(main())
