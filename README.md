# Living Review of WELLBY Cost-Effectiveness Analyses

## Running it

```sh
Rscript -e 'pdf(NULL); source("analysis_0_run.R")'
```

`analysis_0_run.R` draws every graph version, writes what the report reads and builds `report.pdf`
(skipped with a message if LaTeX is missing). The data are the CSVs in `data/gsheets/`;
`analysis_1_gsheets.R` refreshes them from the Google Sheets and is run by hand.

| | |
| --- | --- |
| `analysis_0_run.R` | runs everything below for each graph version, then the PDF |
| `analysis_1_gsheets.R` | Google Sheets to `data/gsheets/*.csv` (needs a sign-in, so not part of the run) |
| `analysis_2_wrangle.R` | reads and cleans the CSVs |
| `analysis_3_graph_data.R` | labels, most and least cost-effective charity, comparison groups |
| `analysis_4_graphs.R` | the graphs, into `graphs/<version>/` |
| `analysis_5_other_graphs.R` | the `other_graphs` version |
| `analysis_6_table.R` | the summary table, as `graphs/<version>/table.docx` |
| `analysis_7_report.R` | `report/numbers.tex` and `report/tables/table_1.tex` |

## The report

`report.tex` holds the prose and **never a computed number as a literal**. What it reads is in
`report/`:

- `preamble.tex`, the HLI look, copied from `research/conversion-analysis`,
- `numbers.tex`, a `\newcommand` per number quoted in the text, written by `analysis_7_report.R`
  from the published sample (the `living_review` version),
- `tables/table_1.tex`, Table 1, a booktabs `longtable` on landscape pages,
- `figures/`, the three charts, copied from `graphs/living_review/` at the end of the run: the
  PNG for the PDF and the SVG for the website. `hli-leaf.png` is the leaf in the page header.

The references are a written list at the end of `report.tex`.

Every number in the prose is a macro, from one of three places:

- **the data**, computed in `analysis_7_report.R`: counts, averages, the most and least
  cost-effective charity, and each charity's cost per WELLBY as `\tearfundCpWB` (two decimals) and
  `\tearfundCpWBRounded`,
- **`data/report_numbers.csv`**, the figures quoted from each evaluation, one row each: `section`
  (the charity as named in the data, or `main` for the body of the report), `name`, `value` as
  printed, and `source`. The macro is the two in camelCase, letters only: `Tearfund`,
  `participants_n` gives `\tearfundParticipantsN`; digits become words (`Free2B` gives `freeTwoB`),
- **worked from those**, in `analysis_7_report.R`: the donation example, Tearfund's cost total and
  Free2B's engagement shares.

Years, section, figure and table numbers, the 0 to 10 scale and the WELLBY definition with its
worked example stay as text. In `report.tex` a macro is written with `{}` after it,
`\tearfundParticipantsN{}`, so the space after it is kept.

## The rest

- `published/` holds each published version of the report as a PDF.
- `papers/` holds the evaluations the review covers, and our World Happiness Report chapter.

## Overleaf

This repo syncs with an Overleaf project, both ways, through Overleaf's GitHub integration.
`report.tex` is at the repo root because Overleaf does not allow a main document in a subfolder.

Neither direction is automatic: **Menu → GitHub** in Overleaf has a button each way.

| | |
| --- | --- |
| Repo → Overleaf | commit and push, then **Pull GitHub changes into Overleaf** |
| Overleaf → repo | **Push Overleaf changes to GitHub**, then `git pull` |

Anyone can edit `report.tex` and `report/preamble.tex`: R never writes those. `report/numbers.tex`,
`report/tables/` and `report/figures/` are written by R, and an edit made to them in Overleaf is
lost on the next run. Each generated `.tex` file opens with a line saying so.

## The website

Download the Overleaf project (**Menu → Download → Source**) and convert it with
`website/reports/overleaf.py`; see the README there.
