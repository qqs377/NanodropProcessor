---
name: nanodrop-processor
description: Turn a Nanodrop protein-concentration export (.tsv) into the formatted dilution table (µL sample, 10X RTC and loading buffer per sample to reach a target µg/µL) as an Excel sheet, or append it to an existing workbook. Use when asked to process Nanodrop readings, calculate sample dilutions or loading volumes.
---

# Nanodrop Processor 2.0

Two ways to run it, from **this folder** (the folder holding this SKILL.md):

- **For agents / terminal:** `nanodrop_cli.R` (same calculations and Excel layout as the app).
- **For the person, interactively:** the Shiny app `app.R` (preview, edit total volume per row, then save).
  Start it with `Rscript -e "shiny::runApp('app.R', launch.browser=TRUE)"`. Use the app when they want to adjust rows by hand.

## Command

```
Rscript nanodrop_cli.R --tsv "<export.tsv>" --sample-name "<client or project>" --instrument "<instrument>" [options]
```
| Option | Default | Meaning |
|---|---|---|
| `--total-volume` | 40 | total volume, µL |
| `--rtc-volume` | total volume / 10 | µL of 10X RTC (1/4 dil) |
| `--conc-factor` | 0.05 | target concentration, µg/µL |
| `--description "<line>"` | the standard LB text, computed from the factor | lines under the table (repeat for several) |
| `--out "<folder or file.xlsx>"` | next to the TSV | output; file name `<sample name>_<MMDDYY>.xlsx` |
| `--append-to "<file.xlsx>"` | | add the table under the existing content of Sheet1; saves `<file>_updated.xlsx`, original unchanged |

Output: the title `<sample name>_<MMDDYY>(<instrument>)`, the table printed, and a line `RESULT_FILE: <path>`.
Exit status 1 on errors (unreadable TSV, no Sample/Protein columns: it lists the columns it found).

**Check the warning line:** `WARNING: some samples are too dilute` means at least one sample needs more volume than
the total (negative "ul LB added"). Report those samples to the person; don't adjust anything yourself.

## Calculation (per sample, readings averaged)

nanodrop conc = (Reading 1 + Reading 2) / 2 · µL sample = factor × total volume / conc ·
µL LB = total volume − RTC − µL sample. Samples are ordered by measurement time.

## Setup on a new PC

R 4.x. `nanodrop_cli.R` installs `readr`, `dplyr`, `openxlsx` on first run; the app also needs `shiny` and `DT`.
`Rscript` may not be on PATH: use `C:\Program Files\R\R-<version>\bin\Rscript.exe`.
