# Body mass index of wives and husbands across household income in Türkiye: analysis code and aggregated outputs

Version 1.0.0 (2026-12-24), archived on Zenodo at https://doi.org/10.5281/zenodo.25634908

Authors:

- Salim Yılmaz, Acibadem Mehmet Ali Aydinlar University, ORCID [0000-0003-2405-5084](https://orcid.org/0000-0003-2405-5084)
- Ahmet Murat Günal, Haliç University, ORCID [0000-0001-9109-1080](https://orcid.org/0000-0001-9109-1080)

This package contains the R and Python code of a cross-sectional analysis of couples (a wife and a husband living in the same household) in national household surveys of Türkiye, and the aggregated outputs of that analysis: tables, figures, figure data, and the file of reported numbers. The outcome is the within-couple difference in self-reported body mass index (BMI; wife minus husband). The analyses describe how this difference, and the BMI of each spouse, vary with household income rank (the weighted fractional rank of equivalized household income among the couples of each survey, from 0 to 1). Estimates are associations; no causal model is fitted. The analysis plan, its version history, and the definitions of all analyses are in `docs/Analysis_Plan.md`. The package contains no record-level data.

## Data

The microdata of the Turkish Statistical Institute (TurkStat, TÜİK in Turkish) are not distributed with this package. They were obtained from TurkStat through a formal application for microdata access, and under the Turkish Statistics Law No. 5429 they may not be redistributed. Researchers can apply to TurkStat for the same files.

Surveys used:

| Short name in the outputs | TurkStat survey | Abbreviation in the code, file names, and keys of `Results/sayilar.json` |
|---|---|---|
| SILC 2025 | Income and Living Conditions Survey 2025 (primary survey) | GYKA (`gyka`) |
| Health Survey 2022 | Türkiye Health Survey 2022 | TSA (`tsa`) |
| Older Persons Survey 2023 | Türkiye Older Persons Profile Survey 2023 (persons aged 50 years or older) | TYPA (`typa`) |
| Child Survey 2022 | Türkiye Child Survey 2022 (sister–brother pairs aged 2–17 years; exploratory comparison only) | TÇA (`tca`) |

The full survey names follow the TurkStat microdata documentation. The tables, figures, and captions use the short names; the code, the module outputs, the figure data, and the keys of `Results/sayilar.json` use the abbreviations. One measurement check also uses the published summary table of measured obesity by region of the Turkey Nutrition and Health Survey 2017 (Ministry of Health); its values are written in `Codes/R/04_oku_tca.R`.

All files of this package are aggregated. No cell based on an unweighted count of 1–19 is shown (such cells are shown as "<20" or "not shown", or left empty), and no count of 1–19 can be recovered as the difference of two counts shown together (for example, couples and households, women and men, or successive steps of a sample flow). The definitions of the derived variables (name, source variables, coding, survey and unit of analysis, description) are in `variable_definitions.tsv`; the names of derived variables are the internal short names used in the code (for example, prefix `k_` for the wife and `e_` for the husband).

Figure data: `R_Data ve Python Data/figur_verileri/` in this package holds only the aggregated figure data that the figure scripts in `Codes/figur_modulleri/` read (estimates, intervals, and counts of at least 20). The other folders that the R run creates locally under `R_Data ve Python Data/` (the derived files of each survey and the read and bootstrap caches) contain person-level data and are never distributed.

Panel (d) of Figure 3 is built by `Codes/figur_modulleri/figure3.py` from two module outputs of the R run, `Results/Supplementary/K0_separate_slopes.csv` and `Results/Supplementary/A4_all_adults_slopes.csv`. Both are included at the same relative path. They passed the same small-cell rules as the other outputs: a count of 1–19 is not shown, and when two counts in a row differ by 1–19, the second count is withheld. The other module outputs of the R run are not included; their content is in the formatted tables.

## Repository structure

```
README.md, LICENSE, CITATION.cff, .zenodo.json
variable_definitions.tsv      definitions of all derived variables
Codes/
  analiz.R                    single entry point of the analysis (needs the microdata)
  R/                          shared set-up (00_ortak.R), reading of the four surveys (01–04), reference counts (05),
                              estimation tools (06), analysis modules A, J, B, C, E, M, S, K (10–80),
                              tables (90–96), and kos.R (runs single steps)
  figurler.py                 entry point of Figures 1–3
  figur_stili.py              style of the figures (font, palette, sizes, number formatters)
  figur_denetim.py            figure checks (palette, color-vision and grayscale panels)
  figur_modulleri/            figure1.py, figure2.py, figure3.py
  etiketler.json              all labels, table headings, footnotes, caption parts, and the field-name map
  araclar/                    builders of the Word versions of the tables (not needed for csv and xlsx)
  denetim/                    sozdizimi_denetle.R (syntax check of the R scripts)
  fonts/IBMPlexSans/          font of the figures with its license (OFL.txt)
docs/
  Analysis_Plan.md            analysis plan with version history and dated amendments
Results/
  sayilar.json                every reported number, keyed by analysis code
  Tables/                     Table1 and Table2: formatted csv and structure file (_yapi.json)
  Supplementary/formatted/    Supplementary Tables S1–S36: formatted csv and structure file (_yapi.json)
  Supplementary/              supplementary_listesi.csv and the two module outputs used by Figure 3(d)
  tablolar_tumu.xlsx          all tables, one sheet per table
  paket_atiflari.txt          citations of the R packages
  sessionInfo.txt             R session information of the last run
Figures/
  Figure1–3                   PNG and TIFF (600 dpi) and PDF (vector, fonts embedded); figur_altyazilari.md (captions)
R_Data ve Python Data/figur_verileri/   aggregated data read by the figure scripts
```

Tables. Each table has a formatted csv (the table as shown) and a structure file with the title, the column headings, the footnotes, and the row types, which `Codes/araclar/tablo_docx.py` reads to build the Word version. Table 1 and Table 2 are `Results/Tables/Table1.csv` and `Results/Tables/Table2.csv`. `Results/Supplementary/supplementary_listesi.csv` gives the number, title, and source code of each Supplementary table:

| Table | Formatted csv | Structure file |
|---|---|---|
| S1 | `Results/Supplementary/formatted/akis.csv` | `akis_yapi.json` |
| S2 | `Results/Supplementary/formatted/uyum.csv` | `uyum_yapi.json` |
| S3 | `Results/Supplementary/formatted/tanimlar.csv` | `tanimlar_yapi.json` |
| S4 | `Results/Supplementary/formatted/dislanan.csv` | `dislanan_yapi.json` |
| S5 | `Results/Supplementary/formatted/yazilim.csv` | `yazilim_yapi.json` |
| S6 | `Results/Supplementary/formatted/gelir_gruplari.csv` | `gelir_gruplari_yapi.json` |
| S7 | `Results/Supplementary/formatted/gelir_dilimleri.csv` | `gelir_dilimleri_yapi.json` |
| S8 | `Results/Supplementary/formatted/birincil_ek.csv` | `birincil_ek_yapi.json` |
| S9 | `Results/Supplementary/formatted/es_egimleri.csv` | `es_egimleri_yapi.json` |
| S10 | `Results/Supplementary/formatted/cift_tipleri.csv` | `cift_tipleri_yapi.json` |
| S11 | `Results/Supplementary/formatted/obez_es_kadin.csv` | `obez_es_kadin_yapi.json` |
| S12 | `Results/Supplementary/formatted/donus_yeri.csv` | `donus_yeri_yapi.json` |
| S13 | `Results/Supplementary/formatted/benzerlik.csv` | `benzerlik_yapi.json` |
| S14 | `Results/Supplementary/formatted/ogun_betimsel.csv` | `ogun_betimsel_yapi.json` |
| S15 | `Results/Supplementary/formatted/ogun_gelir.csv` | `ogun_gelir_yapi.json` |
| S16 | `Results/Supplementary/formatted/ogun_dort_grup.csv` | `ogun_dort_grup_yapi.json` |
| S17 | `Results/Supplementary/formatted/sik_gyka.csv` | `sik_gyka_yapi.json` |
| S18 | `Results/Supplementary/formatted/sik_tsa.csv` | `sik_tsa_yapi.json` |
| S19 | `Results/Supplementary/formatted/egitim.csv` | `egitim_yapi.json` |
| S20 | `Results/Supplementary/formatted/kazanc.csv` | `kazanc_yapi.json` |
| S21 | `Results/Supplementary/formatted/ardisik.csv` | `ardisik_yapi.json` |
| S22 | `Results/Supplementary/formatted/egitim_gelir.csv` | `egitim_gelir_yapi.json` |
| S23 | `Results/Supplementary/formatted/cocuk.csv` | `cocuk_yapi.json` |
| S24 | `Results/Supplementary/formatted/yetiskinler.csv` | `yetiskinler_yapi.json` |
| S25 | `Results/Supplementary/formatted/kardesler.csv` | `kardesler_yapi.json` |
| S26 | `Results/Supplementary/formatted/yanitlayan.csv` | `yanitlayan_yapi.json` |
| S27 | `Results/Supplementary/formatted/kilo_boy.csv` | `kilo_boy_yapi.json` |
| S28 | `Results/Supplementary/formatted/kaydirma.csv` | `kaydirma_yapi.json` |
| S29 | `Results/Supplementary/formatted/basamak.csv` | `basamak_yapi.json` |
| S30 | `Results/Supplementary/formatted/bolgesel.csv` | `bolgesel_yapi.json` |
| S31 | `Results/Supplementary/formatted/duyarlilik_ozet.csv` | `duyarlilik_ozet_yapi.json` |
| S32 | `Results/Supplementary/formatted/duyarlilik_sonuc.csv` | `duyarlilik_sonuc_yapi.json` |
| S33 | `Results/Supplementary/formatted/duyarlilik_tasarim.csv` | `duyarlilik_tasarim_yapi.json` |
| S34 | `Results/Supplementary/formatted/duyarlilik_ornek.csv` | `duyarlilik_ornek_yapi.json` |
| S35 | `Results/Supplementary/formatted/duyarlilik_yas.csv` | `duyarlilik_yas_yapi.json` |
| S36 | `Results/Supplementary/formatted/duyarlilik_gelir.csv` | `duyarlilik_gelir_yapi.json` |

Reported numbers. `Results/sayilar.json` holds every number that can be reported. Keys start with the analysis code of `docs/Analysis_Plan.md` (for example `A0.primary`, `J2.crossover.gyka.shift_000`); survey parts of the keys use the abbreviations above (`gyka`, `tsa`, `typa`, `tca`), and level-dependent quantities carry the reporting-shift scenario (`shift_000` … `shift_200`, a shift of 0.00 to 2.00 kg/m²). An entry holds the unrounded estimate, the interval limits and their type (`interval_type`), the rounded text, the unit, the number of couples (`n`; for a share, the denominator; `n` is empty where the denominator would equal the count of a category, as in the shares of Table 1, and "<20" where a cell is smaller than 20) and, where defined, the number of households, the standard error, the minimum detectable difference, the design effect that would overturn the result, or the magnitude excluded by the interval. Some quantities appear under more than one field name because the analysis modules named them differently:

- minimum detectable difference: `mdd`, `minimum_detectable_difference`, `min_detectable_diff`;
- design effect that would overturn the result: `deff_overturn`, `overturning_deff`, `overturn_multiplier`, `overturn_factor`;
- interval limits: `lower` and `upper` (95% CI, household-clustered, unless `interval_type` says otherwise), and `bootstrap_lower`, `bootstrap_upper`, `bootstrap_interval_type`, `bootstrap_se` for the region-stratified household bootstrap.

The complete map is in `Codes/etiketler.json`, section `alan_adlari`: `kanonik` maps every field name to one canonical name and `etiket` gives the label of each canonical name.

## How to run

Run all commands from the root folder of the package.

### Figures (runs with this package)

```
python Codes/figurler.py
```

`Codes/figurler.py` draws Figures 1–3 from the files of this package: `R_Data ve Python Data/figur_verileri/`, `Results/sayilar.json`, `Results/Supplementary/supplementary_listesi.csv`, the two module outputs `Results/Supplementary/K0_separate_slopes.csv` and `Results/Supplementary/A4_all_adults_slopes.csv`, and `Codes/etiketler.json`. It checks every figure (fonts, minimum type size, number typography, metadata) and stops with exit status 1 if a check fails. `python Codes/figurler.py 2` draws only Figure 2. The run overwrites the figure files in `Figures/` and `Figures/figur_altyazilari.md`, rewrites `R_Data ve Python Data/figur_verileri/K0_A4_fig3d_slopes_age_18_34.csv`, and creates three outputs that are not part of the package: a folder of figure checks and color-vision panels and a folder of caption parts under `Figures/`, and a map of every number in the figures to its source under `Results/`. It needs the Python packages listed under Environment and the `pdffonts` and `pdftotext` programs of Poppler. With the Python versions listed under Environment, a run from a fresh copy of this package reproduced the figure files, `Figures/figur_altyazilari.md`, and the Figure 3(d) data file byte for byte.

### Analysis (needs the microdata)

```
Rscript Codes/analiz.R
```

`Codes/analiz.R` cannot run with this package alone, because it reads the TurkStat microdata. With the microdata files:

1. Create the folder `R_Data ve Python Data/ham_kopya/` and place there the Health Survey 2022 file `TSA_2022_MIKROVERI_REV.csv`, the Older Persons Survey 2023 files `TYPA_FERT_MIKROVERI.csv`, `TYPA_FERTLIST_MIKROVERI.csv`, and `TYPA_HANE_MIKROVERI.csv`, and the Child Survey 2022 files `TCA_Fert_0-17_Mikroveri.csv`, `TCA_Fertliste_Mikroveri.csv`, and `TCA_Hane_Mikroveri.csv` (semicolon-separated, as delivered by TurkStat).
2. SILC 2025 is read from one Parquet file with the person records of the SILC cross-sections 2023–2025, the household variables attached, and a year column `yil` (only `yil == 2025` is used). Give its full path in the environment variable `GYKA_PARQUET`, or create the file `R_Data ve Python Data/yerel_yollar.csv` with the header `ad,yol` and the row `gyka2025,<path to the Parquet file>`.
3. At the start of every run the MD5 checksum of each file is compared with the value in `HAM_VERI` (`Codes/R/00_ortak.R`); the run stops if a file is missing or different.

The run creates the derived files, the caches, and the figure data under `R_Data ve Python Data/`, writes the module outputs, the tables, `Results/tablolar_tumu.xlsx`, and `Results/sayilar.json`, and writes logs and verification outputs to further folders under `Results/`. A single step, or several steps in order, can be run with `Rscript Codes/R/kos.R <step> [<step> ...]`; the steps are listed in the table `ADIMLAR` in `Codes/R/00_ortak.R`. Each step resets the general seed, so a single step gives the same result as in the full run.

Environment variables of the R run:

| Variable | Use |
|---|---|
| `GYKA_PARQUET` | full path of the SILC 2025 Parquet file |
| `T_PYTHON` | Python interpreter used by the table steps (default `python3`) |
| `T_DOCX=0` | skips the Word versions of the tables; the csv and xlsx tables are still written |
| `T_WORD=0` | skips the Microsoft Word step of the Word versions (macOS only) |

The Word versions of the tables need a Word page template that is not part of this package; without it the table steps write a warning to the run log, skip the Word versions, and still write all csv files and `Results/tablolar_tumu.xlsx`.

The table steps `T` and `TS` end with a format scan of the written tables, which is an internal verification script and not part of this package. Without it, both steps skip the scan, write a line to the run log, and finish.

Syntax check without the microdata:

```
Rscript Codes/denetim/sozdizimi_denetle.R
```

## Environment

R (last run; `Results/sessionInfo.txt`):

- R 4.6.1 (aarch64-apple-darwin23), macOS, Apple Accelerate BLAS. The scripts limit BLAS, data.table, and arrow to two threads.
- Attached packages: flextable 0.10.3, officer 0.7.7, writexl 2.0.1, anthroplus 1.1.0, anthro 1.1.0, quantreg 6.1, SparseM 1.84-2, lmtest 0.9-40, zoo 1.9-1, sandwich 3.1-3, survey 4.5, survival 3.8-6, Matrix 1.7-5, jsonlite 2.0.0, arrow 26.0.0, data.table 1.18.6.1. The run stops if a package is missing. Citations of the packages that carry the analyses: `Results/paket_atiflari.txt`.
- Random numbers: Mersenne-Twister, Inversion, Rejection sampling; seeds 20261223 (general), 20261224 (bootstrap), and 20261225 (checks); B = 2000 bootstrap replicates.

Python (figures and Word versions of the tables):

- Python 3.13.16 with matplotlib 3.11.2, NumPy 2.5.4, pandas 3.0.6, Pillow 12.3.0, colorspacious 1.1.2, python-docx 1.2.0, lxml 6.1.3.
- The figures use IBM Plex Sans from `Codes/fonts/IBMPlexSans/`; the font files are registered at run time, so no installation is needed.

## License

The code and the aggregated outputs of this package are released under the MIT License (`LICENSE`). The IBM Plex Sans font files are distributed under the SIL Open Font License 1.1 (`Codes/fonts/IBMPlexSans/OFL.txt`). The TurkStat microdata are not part of this package and remain subject to the TurkStat terms of use. Citation metadata: `CITATION.cff`.
