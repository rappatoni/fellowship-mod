# Evidence for the G4 packet

Written by the implementing model (Claude Opus 5.5).

- `mini-provers/` — plan item 27: Rocq 9.3.0 and Vampire 5.1.2 on the Mac Mini, the versions
  and paths on both machines, and `kernel/tools/prover_check.py` on nine kept certificates of
  the G3 triple check: 32 results, identical on both machines.
- `triple-mini/` — G3 condition 3: `kernel/tools/triple_check.py` (with the condition's two
  fixes) on the full corpus on the Mac Mini (kernel `bc76dc3e…`, fsp `d34ee5bd…`, Rocq 9.3.0,
  Vampire 5.1.2, `--jobs 8`, 25 min 33 s): `REPORT.org`, `results.jsonl.gz`, `run.log`. Every
  one of the 18,055 certificates has the same closing, Rocq and Vampire outcome and the same
  first Rocq or Fellowship error as the MacBook's run (`../G3-evidence/triple/`).
- `export-trial-mini/` — the export trial of plan item 12 on G0's 200 certificates on the Mac
  Mini: 179 compile as exported; every certificate as on the MacBook
  (`../G3-evidence/export-trial-m4/`).
