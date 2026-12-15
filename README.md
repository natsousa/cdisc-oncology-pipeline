# Oncology SDTM QC to ADaM demonstration (pharmaverse)

An end-to-end R example that loads SDTM data, runs data-quality checks, derives
oncology response and time-to-event ADaM datasets, and creates metadata-driven
XPT, define.xml, RTF TLFs and an HTML report.

Packages used:

- [`sdtmchecks`](https://github.com/pharmaverse/sdtmchecks) – general and oncology SDTM checks
- [`admiral`](https://github.com/pharmaverse/admiral) /
  [`admiralonco`](https://github.com/pharmaverse/admiralonco) – ADaM derivations
- [`pharmaversesdtm`](https://github.com/pharmaverse/pharmaversesdtm) – public pilot and oncology example domains
- [`xportr`](https://github.com/atorus-research/xportr) – metadata-driven XPT output
- [`defineR`](https://github.com/dbosak01/defineR) – define.xml and HTML generation
- [`tern`](https://github.com/pharmaverse/tern) / [`rtables`](https://github.com/pharmaverse/rtables) –
  clinical table layouts and statistics
- [`r2rtf`](https://github.com/Merck/r2rtf) – RTF output

```text
SDTM -> sdtmchecks -> ADSL -> ADRS -> ADTTE
                                |        |
                                +--------+--> ADaM XPT + specs/adam_spec.xlsx
                                         +--> define.xml
                                         +--> RTF TLFs and KM plots
                                         +--> HTML report / GitHub Pages
```

## Quick start

```sh
Rscript install.R        # install dependencies
Rscript run_pipeline.R   # run on the bundled example data
Rscript tests/testthat.R # run tests
```

The installer gets Pharmaverse packages from Pharmaverse R-universe and other
dependencies from CRAN. The GitHub Pages workflow also installs the Ubuntu
system libraries required to compile their native R dependencies.

## Using your own SDTM

Put one file per domain in `data/sdtm/` named `<domain>.xpt`, `.sas7bdat` or
`.csv` (lowercase, e.g. `dm.xpt`, `rs.sas7bdat`). Required domains: `dm ds ex rs
tu`; the others are optional and enable additional checks and source dates.

```sh
SDTM_SOURCE=files SDTM_DIR=/path/to/sdtm Rscript run_pipeline.R
```

Options (`config.R`, overridable via environment variables):

| Variable | Default | Purpose |
|---|---|---|
| `SDTM_SOURCE` | `pharmaversesdtm` | `pharmaversesdtm` or `files` |
| `SDTM_DIR` | `data/sdtm` | Folder with SDTM files |
| `OUTPUT_DIR` | `output` | Where results are written |
| `RESPONSE_EVALUATOR` | `INVESTIGATOR` | `INVESTIGATOR` or `INDEPENDENT ASSESSOR` |
| `STOP_ON_HIGH_PRIORITY` | `FALSE` | Abort before ADaM if a High-priority check fails |

## Metadata, define.xml and TLFs

[`specs/adam_spec.xlsx`](specs/adam_spec.xlsx) is the metadata source for the
ADSL, ADRS and ADTTE XPT exports and define.xml. Review it whenever variable
definitions change. The pipeline checks that character values fit the specified
lengths; update the specification instead of silently truncating data.

The pipeline creates:

- `output/define/define.adam.xml`, its HTML rendering and a `defineR` check report.
- `output/tlf/` with RTF demographics, BOR, response-rate, time-to-event and
  treatment-emergent adverse-event tables when source AE data are available.
- Kaplan-Meier plots for OS and PFS with numbers at risk.
- `docs/index.html` plus downloadable artifacts for the bundled example.
  When using `SDTM_SOURCE=files`, the HTML report is written under
  `output/report/` instead.

`defineR` 0.0.6 currently omits a required argument when generating ADaM
define.xml. `R/metadata.R` uses its metadata import, XML generation and
validation helpers with that argument supplied; the XML is still checked using
the package's schema validator.

## GitHub Pages

`.github/workflows/pages.yml` builds and publishes the bundled public example
only. Push the repository to GitHub, then select **Settings > Pages > Build and
deployment > GitHub Actions**. The report contains aggregated example outputs.
Do not publish patient-level data or reports made from real study data to a
public Pages site.

## Study-specific assumptions and limitations

- Randomization date comes from `DS` where `DSDECOD == "RANDOMIZED"`; `ITTFL` is
  set when present.
- Treatment start/end comes from `EX`; screen failures (`ARMCD == "Scrnfail"`)
  are excluded from ADSL.
- Response confirmation, event order and censoring use `admiralonco` defaults.
  Review these rules against the protocol and SAP.
- The bundled domains do not all come from one cancer study: oncology RS/TU/TR
  domains are linked to public CDISC pilot DM/AE data. The outcomes and safety
  tables must not be interpreted clinically.
- The generated define.xml, metadata and RTF tables are training examples, not
  validated submission deliverables. Review metadata against the protocol/SAP
  and run Pinnacle 21 Community separately before any submission.

## Layout

```text
config.R                  pipeline settings
run_pipeline.R            orchestration
R/io.R                    SDTM input and ADaM writing
R/metadata.R              ADaM metadata, XPT and define.xml
R/sdtm_checks.R           sdtmchecks wrapper and summary
R/adsl.R                  ADSL derivation
R/adrs.R                  ADRS derivation (RECIST 1.1)
R/adtte.R                 ADTTE derivation (OS, PFS, DOR)
R/summaries.R             summaries and KM plots
R/tlf.R                   TLF generation
R/report.R                HTML rendering and safe artifact staging
report/report.qmd         Quarto report
specs/adam_spec.xlsx      ADaM metadata specification
ADRG.md                   demonstration ADaM Reviewer’s Guide
.github/workflows/        GitHub Pages workflow
tests/testthat/           tests
```
