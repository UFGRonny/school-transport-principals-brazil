# Fleet ownership, municipal management and the perceived quality of school transport

R code for the article "Fleet ownership, municipal management and the perceived quality of school transport: Evidence from public school principals in Brazil", by Ronny Marcelo Aliaga Medrano and Willer Luciano Carvalho (CECATE-UFG, Universidade Federal de Goiás).

## Data

The survey data are **not** in this repository. They can be requested from the National Fund for Education Development (FNDE), Brazil, without information that identifies the participants.

The scripts expect a file named `BD_Diretores.xlsx`, with the answers on the second sheet and these columns:

| Column | Content |
|---|---|
| `Q2`, `Q4` | State; school network (municipal or other) |
| `Q6` to `Q27` | Ratings of the service, "Péssimo" to "Ótimo" |
| `Q29` to `Q35` | Importance for educational outcomes, "Sem importância" to "Muito importante" |
| `Q42`, `Q43` | School code; IBGE code of the municipality |
| `Type` | Municipal fleet: 1 own, 2 outsourced, 3 mixed, `#N/A` unknown |

The public inputs are included:

- `contexto_municipal_ibge.csv`: population, area, density and rural population (2022 Census) and GDP (2022) of each municipality. Source: IBGE, SIDRA tables 4714, 9923 and 5938.
- `municipios_homonimos.csv`: IBGE codes of municipalities that share their name with another one. They are left out of the fleet sample because the fleet type was linked by name.

## How to run

1. Install R 4.3 or later and the packages `lavaan` (0.7-2 or later; the article uses 0.7-4) and `readxl`.
2. Put the survey file in the same folder as the scripts and set it as the working directory.
3. Run:

```r
source("Analise_Final_Artigo.R", encoding = "UTF-8")            # results 01 to 13
source("Complemento_Contexto_Municipal.R", encoding = "UTF-8")  # results 14 to 19
```

The tables are written to the folder `RESULTADOS_FINAL`. The second script reads parts of the first, so keep both file names.

## Results

`results/` holds the aggregated output and `figures/` the figures of the article. Neither has individual answers.

| File | Content |
|---|---|
| `01_amostra` | Analytical samples |
| `02_descritivas` | Item means by sample and fleet |
| `03_ajuste` | Fit of the measurement models |
| `04_cargas` | Standardized loadings |
| `05_confiabilidade`, `06_HTMT` | Reliability, convergent and discriminant validity |
| `07_caminhos`, `08_wald` | Structural paths and tests across fleets |
| `09_invariancia` | Measurement invariance |
| `10_diferencas_frota` | Differences between fleets |
| `11_outros_diretores`, `12_ICC`, `12b_correlacao_por_nivel` | Ratings by other principals, intraclass correlations, correlations by level |
| `13_pareado` | Own fleet and contracted companies rated by the same principal |
| `14_contexto_por_frota` to `17_caminhos_contexto` | Municipal context: profile, adjusted differences, coefficients, paths |
| `18_sensibilidade_contexto`, `19_tamanho_validacao` | Sensitivity analyses; population effect in the validation sample |

File and column names are in Portuguese. Factors: `VEI` vehicle, `MOT` driver and trip conduct, `MAN` management, `LOG` routes and capacity, `IMP` educational importance. Samples: `fr` fleet sample, `val` validation sample. Common columns: `media` mean, `dp` standard deviation, `dif` difference, `li` and `ls` lower and upper 95% confidence limits.

## License

The code is released under the MIT License (see `LICENSE`).
