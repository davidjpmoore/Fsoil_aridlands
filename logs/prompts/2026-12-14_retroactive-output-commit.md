Yes, commit them now as a documentation commit. Only the tables and figures that
review/rerun_2026-12.md cites (Phase 2 and Phase 3 outputs, params_RECO_*.csv,
metrics files, params_metrics.csv); do not commit the large derived daily files or
anything from data/. Each .meta.json should say "retroactive": true, give the commit
that actually produced the file (not today's HEAD) and use the file's modification
time as the run time. Then log and push as usual.
