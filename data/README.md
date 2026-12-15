# Input data (not included)

The analysis uses an extraction, dated 2026-10-20, of the ECN report that Caixa Econômica Federal makes available to registered developers, for one developer in the state of São Paulo. These are administrative records of a private company and are not public, so they are not distributed with the code.

To run the scripts, place the two files below in this folder (subfolders are also searched) or pass another folder as the first argument of the R scripts. File names are matched exactly.

## `ECN_completa.xlsx`, sheet `Base`

One row per contract signed between 2024-01-04 and 2026-10-20 (5,027 rows). The 13 columns are read by position:

| # | Column in the file | Name in the code | Content |
|---|---|---|---|
| 1 | Contrato | `contract` | contract identifier (not used in the analysis) |
| 2 | Empreendimento | `dev` | development name |
| 3 | Data de assinatura | `sign_date` | signing date |
| 4 | Data de registro | `reg_date` | registration date (empty if pending) |
| 5 | Total financiado | `financed` | financed amount (R$) |
| 6 | Valor de avaliação | `appraisal` | appraisal value (R$) |
| 7 | Greve (rótulo antigo da base limpa) | `strike_old_label` | not used |
| 8 | Evento (1=registrado, 0=pendente) | `event` | 1 = registered, 0 = pending (right-censored) |
| 9 | Data final | `end_date` | registration date, or the cutoff date (2026-10-20) if pending |
| 10 | Dias (assinatura até data final) | `days` | days from signing to `end_date` |
| 11 | Dias de greve vividos | `strike_days` | not used |
| 12 | Fase da assinatura vs greve | `phase` | not used |
| 13 | Alerta | `alert` | not used |

## `ECN.xlsx`, sheets `Unidades em Construção` and `Unidades Entregues`

Full contract history since 2021, used only to date the first contract of each development, which defines the launch batch (contracts signed up to 30 days after it). Columns used: `Empreendimento` (development) and `Data de Assinatura` (signing date).

## Private outputs

`01_main_analysis.R` writes three files to `results/private/`, which is excluded from the repository:

- `development_codes.csv`: key between the codes D01-D44 used in the published results and the development names;
- `delay_by_contract.csv`: predicted delay for each contract of the exposed set E;
- `martingale_points.csv`: martingale residuals together with each contract's controls.
