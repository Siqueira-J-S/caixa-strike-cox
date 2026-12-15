# =============================================================================
# EST5507 - Regression Models (course paper)
# 03_checks.R - two checks reported in the paper (run after 01_main_analysis.R).
#
# 1. Time convention of the mean delay (eq. 8). Risk intervals are (k-1, k], with k in
#    days since signing, and the baseline cumulative hazard jumps at integer times k.
#    Time u_i is the number of days elapsed up to the day before the first exposed day,
#    so the first exposed day is u_i + 1. The delay of each contract is recomputed
#    independently of predict_E() and summarise_pred() in 01_main_analysis.R, checking
#    that (i) no jump at or before u_i enters the conditional curve; (ii) the jump on the
#    first exposed day, u_i + 1, does; (iii) the daily sum of S(k | u_i), k = u_i, ...,
#    tau - 1, reproduces the saved values. For reference, the script also computes the
#    delay that would result if the first exposed day were left out.
# 2. Proportional hazards for the two variables that define the strata. In the main
#    model, development and launch batch define the strata. Each variable is entered as
#    a covariate, with the other as stratum, and proportionality is tested with the
#    Schoenfeld residuals (Grambsch-Therneau test, Kaplan-Meier transform, as in the
#    rest of the analysis):
#      (a) launch batch as covariate, development as stratum;
#      (b) development as covariate (one coefficient per development), launch batch as
#          stratum, in the developments with at least one registration.
#    Like the other diagnostics in the paper, the test assumes independent contracts.
#
# Usage : Rscript 03_checks.R [data_dir]       (from the repository root)
# Output: results/check_delay_convention.csv, results/check_strata_ph_test.csv
# =============================================================================
main_src <- readLines("01_main_analysis.R")
end_6 <- grep("^# ---- 7\\. Reference models", main_src) - 1
stopifnot(length(end_6) == 1)
eval(parse(text = main_src[seq_len(end_6)]))          # sections 1-6: data, models, prediction

# ---- 1. Time convention of the mean delay ----------------------------------------
one_contract <- function(i) {
  e <- E1[i]; ks <- (e$u + 1):e$tau; dates <- e$sign_date + ks
  dl <- bh1[stratum == e$stratum][match(ks, t), dL]
  dl[is.na(dl) | !is_bd(dates)] <- 0                       # no jump outside the contract's business days
  ctrl <- lp_controls(beta1, e$lfin, e$ltv); W <- window_matrix(dates)
  h1 <- exp(ctrl + as.numeric(W %*% beta1[c("G", "P1", "P2")])) * dl; h0 <- exp(ctrl) * dl
  S1 <- c(1, exp(-cumsum(h1))); S0 <- c(1, exp(-cumsum(h0)))            # times u, u + 1, ..., tau
  n <- length(S1)
  S1b <- c(1, exp(-cumsum(h1[-1]))); S0b <- c(1, exp(-cumsum(h0[-1])))  # conditioning on u + 1
  nb <- length(S1b)
  data.table(eid = e$eid, u = e$u, tau = e$tau, signed_before_strike = e$sign_date < G0,
             first_exposed_day = e$sign_date + e$u + 1, jump_on_first_day = dl[1] > 0,
             Delta_independent = sum(S1[-n] - S0[-n]), Delta_without_first_day = sum(S1b[-nb] - S0b[-nb]))
}
chk <- rbindlist(lapply(seq_len(nrow(E1)), one_contract))
chk <- merge(chk, pp$by_contract[, .(eid, Delta_saved = Delta)], by = "eid")
before <- chk[signed_before_strike == TRUE]
res_delay <- data.table(
  quantity = c("contracts_in_E", "signed_before_strike", "of_which_first_exposed_day_2026_09_10",
               "contracts_with_baseline_jump_on_first_exposed_day", "max_abs_diff_Delta_independent_vs_saved",
               "mean_delay_saved", "mean_delay_independent", "mean_delay_without_first_exposed_day"),
  value = c(nrow(chk), nrow(before), sum(before$first_exposed_day == G0), sum(chk$jump_on_first_day),
            max(abs(chk$Delta_independent - chk$Delta_saved)), mean(chk$Delta_saved),
            mean(chk$Delta_independent), mean(chk$Delta_without_first_day)))
stopifnot(all(before$first_exposed_day == G0), max(abs(chk$Delta_independent - chk$Delta_saved)) < 1e-8)
save_csv(res_delay, "check_delay_convention.csv")
print(res_delay)

# ---- 2. Proportional hazards for the stratification variables --------------------
# (a) launch batch as covariate (same fit as in 01_main_analysis.R, without the clustered
#     variance, which the test does not use)
m_a <- coxph(Surv(start, stop, ev) ~ G + P1 + P2 + lfin + ltv + batch + strata(dev), data = long, ties = "efron")
za <- cox.zph(m_a, transform = "km", terms = TRUE)$table
# (b) development as covariate
with_reg <- long[, .(e = sum(ev)), by = dev][e > 0, dev]
dd <- long[dev %in% with_reg]
dd[, dev_f := factor(dev)]
warns <- character(0)
m_b <- withCallingHandlers(
  coxph(Surv(start, stop, ev) ~ G + P1 + P2 + lfin + ltv + dev_f + strata(batch), data = dd, ties = "efron"),
  warning = function(w) { warns <<- c(warns, conditionMessage(w)); invokeRestart("muffleWarning") })
zb <- cox.zph(m_b, transform = "km", terms = TRUE)$table
res_strata <- rbind(
  data.table(test = "batch_as_covariate", term = rownames(za), za, contracts = uniqueN(long$id), registrations = sum(long$ev),
             levels = NA_integer_, warnings = 0L, coef_max_abs = max(abs(coef(m_a)))),
  data.table(test = "development_as_covariate", term = rownames(zb), zb, contracts = uniqueN(dd$id), registrations = sum(dd$ev),
             levels = nlevels(dd$dev_f), warnings = length(warns), coef_max_abs = max(abs(coef(m_b)), na.rm = TRUE)))
save_csv(res_strata, "check_strata_ph_test.csv")
print(res_strata)
if (length(warns)) print(unique(warns))
cat("Done.\n")
