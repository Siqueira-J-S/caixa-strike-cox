# Caixa employees' strike and time to registration of housing finance contracts

Code for the paper *Greve dos funcionários da Caixa Econômica Federal e tempo até o registro de contratos de financiamento habitacional: uma aplicação do modelo de Cox com covariáveis dependentes do tempo* (Strike of Caixa Econômica Federal employees and time to registration of housing finance contracts: an application of the Cox model with time-dependent covariates), a course paper for EST5507 – Modelos de Regressão (Regression Models), December 2026. The paper is available in Portuguese (original version) and in English in [`paper/`](paper); the code, outputs and figures in this repository are in English.

**Authors:** Natália Mariani Ferreira Muller and Jonas Santos Siqueira.

## Summary

This study investigates the association between the strike of Caixa Econômica Federal employees, from 10 to 29 September 2026, and the time to registration of financing contracts in the Minha Casa Minha Vida housing program. We analysed 5,027 contracts of a developer in the state of São Paulo, in 44 developments; 352 contracts were right-censored. We used a Cox regression model with time-dependent covariates, stratified by development and launch batch, with cluster-robust variance by development. The registration rate ratio during the strike was estimated at 0.57 (95% CI: 0.35 to 0.93), followed by a recovery in the following week. Although the direction of the association remained stable, its significance depended on the specification of the reference period, and equal or larger reductions were observed in 7 of 42 placebo windows, in periods without a strike. For a subset of 110 exposed contracts, the mean difference in restricted mean times was 2.7 days (95% CI: −3.0 to 8.6), with an estimated maximum potential retention of R$ 2.0 million. Linear regression and accelerated failure time models with a fixed exposure indicator produced significant associations in a year without a strike.

## Repository structure

```
01_main_analysis.R         data preparation, Cox models M0-M5, diagnostics, delay and retained
                           value, reference models R1-R5 and development-level bootstrap
02_additional_analyses.R   alternative specifications, placebo windows, results under M3 and M5,
                           common horizons and bootstrap diagnostics
03_checks.R                time convention of the mean delay; proportional hazards for the two
                           stratification variables
04_figures.py              Figures 1 to 5
paper/                     the paper in English (paper_en.pdf) and in Portuguese (paper_pt.pdf)
data/README.md             description of the input files (the data are not included)
results/                   outputs of the scripts (CSV) and R session information
figures/                   Figures 1 to 5 (PDF and PNG), blue-orange palette
figures/original_palette/  the same figures in the original palette
```

## Paper

- [`paper/paper_en.pdf`](paper/paper_en.pdf): English version.
- [`paper/paper_pt.pdf`](paper/paper_pt.pdf): Portuguese version (original).

The section "Data and code" of the paper refers to the original (Portuguese) script names, which correspond to the files in this repository as follows:

| Name in the paper | File in this repository |
|---|---|
| `secao4_analise.R` | `01_main_analysis.R` |
| `revisao_analises.R` | `02_additional_analyses.R` |
| `verifica_atraso.R`, `verifica_estratos.R` | `03_checks.R` |
| `secao4_figuras.py`, `revisao_figuras.py` | `04_figures.py` |

## Data

The data come from an extraction, dated 2026-10-20, of the ECN report that Caixa makes available to registered developers. They are administrative records of a private company, are not public and are **not included** in this repository; `data/README.md` describes the files and columns the code expects.

The published results contain no contract-level records, and developments are identified only by the codes D01–D44 (the rank of the name in alphabetical order). The two contract-level outputs and the key between codes and names are written to `results/private/`, which is excluded from the repository.

## Requirements

- R (≥ 4.5) with the packages `survival`, `readxl`, `dplyr`, `data.table` and `fixest` (`splines` and `parallel` ship with R). The results were produced with R 4.5.3, survival 3.8-12, fixest 0.14.2, data.table 1.18.4, dplyr 1.2.1 and readxl 1.5.0 (see `results/sessionInfo_*.txt`).
- Python 3 with `pandas`, `numpy` and `matplotlib` (used: Python 3.11, pandas 2.3.3, numpy 2.4.6, matplotlib 3.11.1).

## How to reproduce

From the repository root, with the two input files in `data/`:

```bash
Rscript 01_main_analysis.R                # about 5 min with 12 cores
Rscript 02_additional_analyses.R          # about 15 min with 12 cores
Rscript 03_checks.R                       # about 1 min
python 04_figures.py                      # figures/ (blue-orange palette)
python 04_figures.py --palette original   # figures/original_palette/
```

Another data folder can be given as the first argument of the R scripts. `02_additional_analyses.R` and `03_checks.R` re-run sections 1 to 6 of `01_main_analysis.R` (data, models, diagnostics and prediction functions), so they must be run from the repository root after it; `02_additional_analyses.R` also reads `results/bootstrap_replicates.csv`.

Notes on reproducibility:

- The bootstrap resamples developments with replacement (B = 1,000). Replicate *b* uses the seed 20261206 + *b*, so the results do not depend on the number of cores. On Windows, where `mclapply` runs serially, `01_main_analysis.R` takes about 30 minutes.
- The bootstrap draws developments from their list sorted with R's default collation. The results were produced on Linux with the locale `C.UTF-8`; under a different collation the order of the list, and therefore the bootstrap draws, may change (point estimates are not affected).

## Notation

- Time-dependent windows (indicators equal to 1 on business days inside the window): `G` strike, 2026-09-10 to 2026-09-29; `P1` post-strike week 1, 2026-09-30 to 2026-10-06; `P2` post-strike weeks 2–3, 2026-10-07 to 2026-10-20 (cutoff); `A` pre-strike, 2026-08-21 to 2026-09-09; `Q24` and `Q25` placebo windows on the strike dates of 2024 and 2025.
- Controls: `lfin`, log of the financed amount; `ltv`, financed amount divided by the appraisal value.
- Strata: development × launch batch (contracts signed up to 30 days after the development's first contract). Standard errors are cluster-robust by development.
- Cox models: M0 controls only; M1 adds `G`; **M2** (main model) adds `P1` and `P2`; M3 = M2 + `A`; M4 = M2 + `Q24` + `Q25`; M5 = M2 + `A` + `Q24` + `Q25`.
- Reference models with a fixed exposure indicator (`expo`): R1 linear regression of log time (registered contracts); R2 log-normal and R3 Weibull accelerated failure time models; R4 stratified Cox model. R5 is the Cox model M2 without strata.
- `HR`: hazard ratio (registration rate ratio); `TR`: time ratio; `lcl`, `ucl`: limits of the 95% confidence interval; `se_robust`: cluster-robust standard error.

## Outputs and the paper

Tables and figures are numbered in the same way in both versions of the paper.

| Paper | Files in `results/` | Script |
|---|---|---|
| Table 1 (study variables) | `descriptives.csv`, `business_day_check.csv` | 01 |
| Figure 1 (registrations and pending contracts) | `daily_series.csv` | 01, 04 |
| Figure 2 (Kaplan–Meier curves; medians by development) | `km_groups.csv`, `km_group_medians.csv`, `group_summary.csv`, `development_medians.csv` | 01, 04 |
| Table 2 (nested Cox models: AIC and robust Wald tests) | `model_aic.csv`, `wald_tests.csv` | 01 |
| Tables 3 and A.4 (estimates of M0–M5) | `model_estimates.csv`, `main_model_info.csv` | 01 |
| Figure 3 (diagnostics of M2) | `zph_main.csv`, `schoenfeld_smooth.csv`, `schoenfeld_points.csv`, `coxsnell.csv`, `martingale_deciles.csv`, `influence_by_development.csv`, `fig3_points_outside_axis.csv` | 01, 04 |
| Other diagnostics quoted in the text | `zph_batch_as_covariate.csv`, `zph_lfin_time.csv`, `sensitivity_lfin_time_breslow.csv`, `pspline_test.csv`, `coxsnell_tail.csv`, `influence_by_development_robust.csv`, `check_strata_ph_test.csv` | 01, 02, 03 |
| Table 4 (reference models) | `reference_effects.csv`, `reference_delay_days.csv`, `reference_info.csv`, `unstratified_cox_restricted.csv` | 01, 02 |
| Figure 4 (placebo windows) | `placebo_windows.csv`, `placebo_windows_summary.csv`, `placebo_structure.csv`, `placebo_structure_summary.csv` | 02, 04 |
| Table 5 (mean delay and potential retention under M2, M3 and M5) | `delay_by_specification.csv`, `horizons_info.csv`, `exposed_set_E.csv`, `delay_retained_value.csv`, `check_delay_convention.csv` | 01, 02, 03 |
| Figure 5 (potential retention over time) | `retained_value.csv` | 01, 04 |
| Table A.1 (crude registration rates by window) | `crude_rates_by_window.csv` | 01 |
| Table A.2 (alternative specifications of M2) | `specification_sensitivity.csv`, `specification_sensitivity_info.csv`, `sensitivity_no_controls.csv` | 01, 02 |
| Table A.3 (development-level bootstrap) | `bootstrap_coefficients.csv`, `bootstrap_coefficients_m2_m3_m5.csv`, `bootstrap_diagnostics.csv`, `bootstrap_info.csv`, `bootstrap_replicates.csv`, `bootstrap_replicates_m2_m3_m5.csv` | 01, 02 |

`controls_by_period.csv` and `controls_by_exposure.csv` describe the composition of the controls.

## AI assistance

The code in this repository was developed with the assistance of an artificial intelligence (AI) tool, which was used to write, debug, document and translate the R and Python scripts. The original version of the code, used in the paper, had comments and outputs in Portuguese; this English version was checked by re-running the whole pipeline, and its numerical outputs are identical to those of the original version. The authors are responsible for the analysis and for the interpretation of the results.

## Citation

Muller, N. M. F.; Siqueira, J. S. (2026). *Greve dos funcionários da Caixa Econômica Federal e tempo até o registro de contratos de financiamento habitacional: uma aplicação do modelo de Cox com covariáveis dependentes do tempo*. Course paper, EST5507 – Modelos de Regressão. English version: *Strike of Caixa Econômica Federal employees and time to registration of housing finance contracts: an application of the Cox model with time-dependent covariates*.
