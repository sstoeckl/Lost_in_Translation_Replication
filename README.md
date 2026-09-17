# Replication Code: Lost in Translation?

**Lost in Translation? Risk-Adjusting RMSE for Economic Forecast Performance**  
Lukas Salcher, Sebastian Stöckl, Michael Hanke  
*Journal of Forecasting* (2026). [doi:10.1002/for.70134](https://doi.org/10.1002/for.70134)

This repository reproduces all tables (1–5, A1, A2) and figures (1–4) of the paper.

> [!WARNING]
> **Exact numbers may vary slightly due to data revisions.** The data are
> downloaded at run time from
> [Kenneth French's data library](https://mba.tuck.dartmouth.edu/pages/faculty/ken.french/data_library.html),
> which revises historical returns from time to time. The published results are
> based on data retrieved in April 2025. With a later vintage, individual table
> entries can differ from the published values
> (with data retrieved in September 2026: correlations and R² by at most 0.01,
> the averages in Table 1 by less than 0.2%). `code/06_compare_with_paper.R` lists every deviation in
> `output/tables/comparison_with_paper.csv`.

## Running the code

Requires R (developed with R 4.6.1) and the packages

```r
install.packages(c("dplyr", "tidyr", "purrr", "readr", "stringr", "forcats",
                   "tibble", "ggplot2", "patchwork", "scales", "wesanderson",
                   "colorspace", "MASS", "matrixStats", "zoo", "knitr",
                   "FFdownload"))
```

From the repository root:

```bash
Rscript code/_run_all.R
```

A full run takes about 10 minutes, almost all of it for the simulation. The
downloaded data are cached in `data/ff_data.rds` (with the retrieval date);
outputs are written to `output/tables` (CSV and LaTeX), `output/figures` (PDF)
and `output/session_info.txt`.

## Structure

| Script | Content | Paper |
|---|---|---|
| `code/_run_all.R` | runs all steps | |
| `code/00_setup.R` | packages, configuration, strategy and metric definitions | |
| `code/01_data.R` | download data, monthly excess returns 1964–2023 | Sec. 4.1 |
| `code/02_empirical.R` | rolling 60/36-month training/test windows | Sec. 6 |
| `code/03_simulation.R` | 100,000 simulated months, same rolling windows | Sec. 4.2, 5 |
| `code/04_tables.R` | Tables 1–5, A1, A2 | |
| `code/05_figures.R` | Figures 1–4 | |
| `code/06_compare_with_paper.R` | comparison with the published table values | |
| `code/functions/` | portfolio weights, RAFE/C-RAFE metrics, window evaluation, simulation, tables, plots | Sec. 3 |
| `published_values/` | all table values as printed in the paper | |

## Implementation notes

The code follows the implementation that produced the published results.
Details that go beyond or differ from the description in the paper:

1. **Tangency weights.** The published tables use two normalizations of the
   tangency weights Σ̂⁻¹μ̂: an expected excess return of one, Σ̂⁻¹μ̂ / (μ̂′Σ̂⁻¹μ̂),
   for the simulation (Tables 1–3, A1, A2), and full investment,
   Σ̂⁻¹μ̂ / (1′Σ̂⁻¹μ̂), for the empirical application (Tables 4–5). Both are
   implemented and selectable in `config$tangency_normalization`; the defaults
   reproduce the published results. The tangency weights also enter the
   Kan–Zhou and Tu–Zhou rules.
2. **R².** Panel B of Tables 2–3 reports the adjusted R², Panel B of Tables 4–5
   the squared correlation (`config$r2_type`).
3. **Covariance shrinkage.** Forecast-based portfolio weights use the inverse of
   a shrunk training covariance, 0.8·Σ̂ + 0.2·diag(Σ̂). RAFE, C-RAFE and the
   estimated Sharpe ratio in the Kan–Zhou/Tu–Zhou rules use the unshrunk Σ̂.
4. **Equal volatility.** The weights are computed from the inverse covariance
   matrix, i.e. proportional to 1/√diag(Σ⁻¹).
5. **Long–short portfolios.** The "3-6-3" split (0.3/0.4/0.3 of 12 assets,
   rounded) holds 4/4/4 assets; the perfect-foresight portfolio of the "2-8-2"
   strategy uses a 6/6 split.
6. **Tu–Zhou.** The mixing coefficients are capped at one individually and can
   sum to more than one when the estimated Sharpe ratio is small.
7. **Perfect-foresight Sharpe ratio.** For the tangency portfolio, SR* is the
   analytic maximum √(μ′Σ⁻¹μ); for all other strategies it is the realized
   Sharpe ratio of the perfect-foresight weights in the test window.
8. **Simulation design.** The 100,000 simulated months form one series that is
   evaluated with the same rolling (overlapping) 60/36-month windows as the
   empirical data (99,905 windows).

## Citation

```bibtex
@article{salcher2026lost,
  title   = {Lost in Translation? Risk-Adjusting RMSE for Economic Forecast Performance},
  author  = {Salcher, Lukas and St{\"o}ckl, Sebastian and Hanke, Michael},
  journal = {Journal of Forecasting},
  year    = {2026},
  doi     = {10.1002/for.70134}
}
```
