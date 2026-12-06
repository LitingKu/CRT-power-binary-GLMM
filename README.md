# CRT-power-binary-GLMM

Maximum likelihood power calculation for **parallel cluster randomized trials (CRTs) with binary outcomes** analysed with a logistic generalized linear mixed model (GLMM).

This is the code for my M.S. thesis, *Power Calculation for Cluster Randomized Trials with Binary Outcomes* (Li-Ting Ku, Department of Biostatistics, Yale School of Public Health, 2023; advisor: Dr. Xin Zhou). The thesis is in [`docs/`](docs/Ku_2023_MS_thesis_CRT_power.pdf), and there is a summary on [my website](https://litingku.github.io/projects/crt-power-thesis/).

## What it does

Standard sample-size formulas for CRTs inflate an individually randomized sample size by a design effect, `1 + (K − 1)ρ`, and rely on a normal approximation. For **rare binary outcomes**, this can over- or underestimate power. This code:

1. finds the GLMM parameters (intercept α, log-odds ratio β, random-effect variance τ²) that match the target prevalences `P0` and `P1` and the ICC `ρ` (Newton's method with Gauss–Hermite quadrature, [`R/Newton.R`](R/Newton.R));
2. computes the asymptotic variance of the maximum likelihood estimate of β from the Fisher information. Here the random cluster effect is integrated out with 20-point Gauss–Hermite quadrature, and the expectation is taken over the binomial cluster totals ([`R/Variance_Cal_new.R`](R/Variance_Cal_new.R) and its helper files);
3. returns the power of the two-sided Wald test, alongside the normal-approximation power for comparison ([`R/Main_waldPower.R`](R/Main_waldPower.R)).

[`simulation/simulation.R`](simulation/simulation.R) estimates "true" power by simulating trials from the GLMM and fitting them with `lme4::glmer`. The thesis used 100,000 replicates per setting.

## Requirements

R (tested with R 4.3) and the packages:

```r
install.packages(c("pwr", "lme4", "ggplot2", "scales"))
# gaussquad (Gauss–Hermite quadrature rules). If it is not available from CRAN, install it from the CRAN mirror on GitHub:
install.packages("remotes"); remotes::install_github("cran/gaussquad")
```

## Quick start

Run from the repository root:

```bash
Rscript example.R
```

```r
source("R/Main_waldPower.R")
PowerCal(P0 = 0.10, P1 = 0.06, rho = 0.07, K = 100, I = 62)
#   alpha      beta  tau.Square  variance   var_nor   power.ML  power.Normal
#  -2.479   -0.589       0.753     0.0286   0.00019     0.936         0.832
```

| Argument | Meaning |
|---|---|
| `P0` | outcome prevalence in the control arm |
| `P1` | outcome prevalence in the intervention arm |
| `rho` | intraclass correlation (ICC) |
| `K` | number of people per cluster |
| `I` | number of clusters per arm |

`power.ML` is the maximum likelihood (Wald test) power and `power.Normal` is the design-effect / normal-approximation power, both at a two-sided α = 0.05.

## Reproducing the thesis results

| Trial (design parameters) | Normal approximation | Maximum likelihood | Simulation (thesis) |
|---|---|---|---|
| Adolescent tobacco-use prevention, Hovell et al. 1996 (P0 = 0.10, P1 = 0.06, ICC = 0.07, K = 100, I = 62) | 83% | 94% | 92% |
| Exclusive breastfeeding, Kimani-Murage et al. 2013 (P0 = 0.02, P1 = 0.12, ICC = 0.05, K = 45, I = 7) | 80% | 70% | 71% |

`example.R` reproduces the first two columns. `simulation/simulation.R` reproduces the simulation column (set `n_rep` to 100000 to match the thesis; this takes a long time). `figures/F1.R` and `figures/F2.R` redraw the power curves in Figures 1 and 2 from the saved results.

## Repository layout

```
R/
  Main_waldPower.R      PowerCal(): ML (Wald) power and normal-approximation power
  Newton.R              solve for alpha, beta, tau^2 from P0, P1 and ICC
  Variance_Cal_new.R    asymptotic variance of beta-hat from the Fisher information
  P_Z_n.R, P_Z_large.R  marginal distribution of cluster totals (exact; normal approximation for K >= 500)
  alpha_der_n.R, beta_der_n.R, tauS_der_n.R, denominator_n.R   score components
  NormApprox_power.R    design-effect / normal-approximation power
simulation/simulation.R simulation-based power with lme4::glmer
figures/F1.R, F2.R      power-curve figures from the thesis
example.R               worked examples (two published trials)
docs/                   the thesis (PDF)
```

## Citation

Ku, L.-T. (2023). *Power Calculation for Cluster Randomized Trials with Binary Outcomes*. M.S. thesis, Department of Biostatistics, Yale School of Public Health.
