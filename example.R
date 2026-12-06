# Maximum likelihood vs. normal-approximation power for parallel cluster randomized trials
# with a binary outcome (logistic GLMM). Run from the repository root: Rscript example.R
source("R/Main_waldPower.R")

# PowerCal(P0, P1, rho, K, I)
#   P0  : outcome prevalence in the control arm
#   P1  : outcome prevalence in the intervention arm
#   rho : intraclass correlation (ICC)
#   K   : number of people per cluster
#   I   : number of clusters per arm
# Returns alpha, beta, tau^2 (GLMM parameters matching P0, P1 and rho), the variance of beta-hat,
# and the power from the maximum likelihood (power.ML) and normal approximation (power.Normal) methods.

# Application 1: Adolescent Tobacco-Use Prevention Trial (Hovell et al., 1996)
print(PowerCal(P0 = 0.10, P1 = 0.06, rho = 0.07, K = 100, I = 62))

# Application 2: Exclusive Breastfeeding Intervention Trial (Kimani-Murage et al., 2013)
print(PowerCal(P0 = 0.02, P1 = 0.12, rho = 0.05, K = 45, I = 7))
