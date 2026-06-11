# Jenner compatibility tests

This directory was added by a pull request from the
[Jenner](https://jenneranalytics.com) project. Each `tNNN_*` subdirectory
contains a small, self-contained test built from a macro in this
repository's `SAS/` folder, ready to run against the hosted Jenner API —
a SAS-compatible engine with support for 200+ procedures.

## What's in here

```
jenner-check/
├── README.md                    # this file
├── run_jenner.sas               # runner for SAS (proc http)
├── run_jenner.sh                # runner for bash + curl
├── run_jenner.bat               # runner for Windows
├── t001_macro_collapse_stays/   # collapse_stays.sas + its example call
├── t002_macro_shiftrotate/      # shiftrotate.sas + the example polygon
└── t003_macro_aschisto/         # ascii_histo.sas in distonly mode
```

Each bundle contains:

```
tNNN_<name>/
├── script.sas       # the macro from SAS/ plus a small driver
├── autoexec.sas     # options + any per-bundle setup
├── expected.json    # fields a passing run is expected to produce
├── expected/        # captured log, listing and artifact links
└── meta.json        # provenance: source file, blob sha, notes
```

## How to run

From inside `jenner-check/`:

```bash
./run_jenner.sh --all                        # every bundle
./run_jenner.sh t001_macro_collapse_stays    # one bundle
```

or submit a bundle from SAS itself with `run_jenner.sas`, or with curl:

```bash
cat tNNN_x/autoexec.sas tNNN_x/script.sas > /tmp/submit.sas
curl -X POST https://api.jenneranalytics.com/v1/run \
  -F "script=@/tmp/submit.sas" -F "deterministic=1" -F "timeout=60"
```

No account or license is needed to run these. Merge, tweak, or delete
this directory freely — it has no dependencies on the rest of the repo.

## Don't want future PRs from us?

Reply to this PR with `no-more-prs` (case-insensitive) anywhere in a
comment, or open an issue titled `jenner-check: opt out`. We'll record
your repo as "do-not-contact" and stop automated PRs.

## About this project

Jenner is a SAS-compatible engine. Full context is at
[jenneranalytics.com](https://jenneranalytics.com).
