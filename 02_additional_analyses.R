# =============================================================================
# EST5507 - Regression Models (course paper)
# 02_additional_analyses.R - additional analyses (run after 01_main_analysis.R).
#
# The script re-runs sections 1 to 6 of 01_main_analysis.R (data preparation, models
# M0-M5, diagnostics and prediction functions) and adds:
#   A. specification sensitivity: day of week, Poisson regression and a discrete-time
#      model with complementary log-log link (fixest package);
#   B. influence (leaving out one development at a time) with robust variance;
#   C. unstratified Cox model fitted to the same sample as the other reference models;
#   D. multiple placebo windows (consecutive blocks of 14 business days before the
#      strike) and the full strike structure (14 + 5 + 9 business days) shifted in time;
#   E. delay and retention under M2, M3 and M5, common integration horizons and
#      diagnostics of the development-level bootstrap (convergence warnings and
#      registrations per window).
#
# Usage   : Rscript 02_additional_analyses.R [data_dir]     (from the repository root)
# Output  : results/*.csv (see README.md)
# Packages: those of 01_main_analysis.R and fixest.
# Runtime : about 15 minutes with 12 cores.
# =============================================================================
main_src <- readLines("01_main_analysis.R")
end_6 <- grep("^# ---- 7\\. Reference models", main_src) - 1
stopifnot(length(end_6) == 1)
eval(parse(text = main_src[seq_len(end_6)]))          # sections 1-6: data, models, diagnostics, prediction
suppressPackageStartupMessages(library(fixest))

row_hr <- function(est, se, term, spec) data.table(specification = spec, term = term, coef = est, se = se,
  HR = exp(est), lcl = exp(est - qnorm(.975) * se), ucl = exp(est + qnorm(.975) * se), p = 2 * pnorm(-abs(est / se)))
win3 <- c("G", "P1", "P2")
from_cox <- function(m, spec, vars = win3) { s <- coef_table(m, spec)[term %in% vars]
  row_hr(s$coef, s$se_robust, s$term, spec) }

# ---- A. Specification sensitivity (Table A.2) ------------------------------------
long[, weekday := factor(as.POSIXlt(cal)$wday)]
long[, cell := paste(stratum, stop, sep = "@")]          # stratum x time since signing
m_weekday <- fit_cox("G + P1 + P2 + lfin + ltv + weekday")
m_bres <- fit_cox("G + P1 + P2 + lfin + ltv", ties = "breslow")
no_ssc <- ssc(K.adj = FALSE, G.adj = FALSE)               # no small-sample correction, as in coxph
m_pois <- fepois(ev ~ G + P1 + P2 + lfin + ltv | cell, data = long, vcov = ~dev, ssc = no_ssc, notes = FALSE)
m_cll  <- feglm(ev ~ G + P1 + P2 + lfin + ltv | cell, data = long, family = binomial(link = "cloglog"),
                vcov = ~dev, ssc = no_ssc, notes = FALSE)
from_fixest <- function(m, spec) row_hr(coef(m)[win3], se(m)[win3], win3, spec)
sens <- rbindlist(list(
  from_cox(mods$M2, "M2"), from_cox(mods$M3, "M3", c(win3, "A")), from_cox(mods$M4, "M4", c(win3, "Q24", "Q25")),
  from_cox(mods$M5, "M5", c(win3, "A", "Q24", "Q25")), from_cox(fit_cox("G + P1 + P2"), "M2 without controls"),
  from_cox(m_bres, "M2, Breslow ties"), from_cox(m_tv, "M2 with lfin x log(t)"),
  from_cox(m_weekday, "M2 with day of week"), from_fixest(m_pois, "Poisson (stratum x time)"),
  from_fixest(m_cll, "Discrete time, complementary log-log")))
save_csv(sens, "specification_sensitivity.csv")
save_csv(data.table(
  max_diff_poisson_breslow = max(abs(coef(m_pois)[names(coef(m_bres))] - coef(m_bres))),
  obs_poisson = nobs(m_pois), obs_cloglog = nobs(m_cll), rows = nrow(long),
  cells_with_registration = long[, sum(ev), by = cell][V1 > 0, .N],
  converged_poisson = isTRUE(m_pois$convStatus), converged_cloglog = isTRUE(m_cll$convStatus),
  wald_weekday_p = wald_robust(m_weekday, grep("^weekday", names(coef(m_weekday)), value = TRUE))$p,
  M2_iter = mods$M2$iter), "specification_sensitivity_info.csv")

# ---- B. Influence with robust variance -------------------------------------------
loo_robust <- rbindlist(mclapply(devs, function(e) {
  s <- coef_table(fit_cox("G + P1 + P2 + lfin + ltv", data = long[dev != e]), e)[term == "G"]
  data.table(development = dev_code(e), HR_G = s$HR, lcl = s$lcl, ucl = s$ucl, p = s$p)
}, mc.cores = N_CORES))
save_csv(loo_robust, "influence_by_development_robust.csv")

# ---- C. Unstratified Cox model in the same sample as the reference models ---------
long_r <- long[stratum %in% strata_with_event]
long_r[, one_stratum := "all"]; E1[, one_stratum := "all"]
m5r  <- fit_cox("G + P1 + P2 + lfin + ltv", data = long_r, stratified = FALSE)
m5rp <- fit_cox("G + P1 + P2 + Q24 + Q25 + lfin + ltv", data = long_r, stratified = FALSE)
D5r <- predict_E(coef(m5r), breslow(coef(m5r), long_r, scol = "one_stratum"), E1, scol = "one_stratum")[, sum(D)] / nrow(E1)
save_csv(rbind(from_cox(m5r, "base", win3), from_cox(m5rp, "placebo", c("G", "Q24", "Q25")))[
  , `:=`(contracts = uniqueN(long_r$id), mean_delay = D5r)], "unstratified_cox_restricted.csv")

# ---- D. Multiple placebo windows (Figure 4) ---------------------------------------
# consecutive, non-overlapping blocks of 14 business days (the length of the strike), from
# 2024-04-01 to the day before the pre-strike window; each block enters model M2 on its own
bdays <- cal_all[is_bd(cal_all)]
i0 <- which(bdays >= as.Date("2024-04-01"))[1]
first_idx <- seq(i0, length(bdays) - 13, by = 14)
blocks <- data.table(window_start = bdays[first_idx], window_end = bdays[first_idx + 13])[window_end < as.Date(win_dates$A[1])]
base_pl <- long[, .(start, stop, ev, dev, batch, cal, G, P1, P2, lfin, ltv)]
plac <- rbindlist(mclapply(seq_len(nrow(blocks)), function(k) {
  d <- copy(base_pl)[, Q := in_window(cal, blocks$window_start[k], blocks$window_end[k])]
  s <- coef_table(fit_cox("G + P1 + P2 + Q + lfin + ltv", data = d), "placebo")
  q <- s[term == "Q"]; g <- s[term == "G"]
  data.table(window_start = blocks$window_start[k], window_end = blocks$window_end[k], registrations = d[Q == 1, sum(ev)],
             pending_per_day = d[Q == 1, .N] / 14, HR = q$HR, lcl = q$lcl, ucl = q$ucl, p = q$p, HR_G = g$HR)
}, mc.cores = N_CORES))
save_csv(plac, "placebo_windows.csv")
hr_g <- exp(coef(mods$M2)["G"])
save_csv(data.table(windows = nrow(plac), HR_min = min(plac$HR), HR_q25 = quantile(plac$HR, .25),
  HR_median = median(plac$HR), HR_q75 = quantile(plac$HR, .75), HR_max = max(plac$HR),
  at_or_below_strike = sum(plac$HR <= hr_g), significant_5pct = sum(plac$p < .05),
  significant_below_1 = sum(plac$p < .05 & plac$HR < 1), significant_above_1 = sum(plac$p < .05 & plac$HR > 1),
  log_distance_at_least_strike = sum(abs(log(plac$HR)) >= abs(log(hr_g))), sd_log_HR = sd(log(plac$HR)),
  windows_2025 = plac[window_start >= as.Date("2025-01-01"), .N],
  at_or_below_strike_2025 = plac[window_start >= as.Date("2025-01-01"), sum(HR <= hr_g)],
  significant_2025 = plac[window_start >= as.Date("2025-01-01"), sum(p < .05)],
  HR_G_min = min(plac$HR_G), HR_G_max = max(plac$HR_G)), "placebo_windows_summary.csv")
# full strike structure (14 + 5 + 9 business days: strike, post-strike 1 and post-strike 2) shifted in
# time, in consecutive blocks of 28 business days; joint robust Wald test of the three placebo windows
first3 <- seq(i0, length(bdays) - 27, by = 28)
first3 <- first3[bdays[first3 + 27] < as.Date(win_dates$A[1])]
plac3 <- rbindlist(mclapply(first3, function(i) {
  d <- copy(base_pl)[, `:=`(QG = in_window(cal, bdays[i], bdays[i + 13]), Q1 = in_window(cal, bdays[i + 14], bdays[i + 18]),
                            Q2 = in_window(cal, bdays[i + 19], bdays[i + 27]))]
  m <- fit_cox("G + P1 + P2 + QG + Q1 + Q2 + lfin + ltv", data = d)
  s <- coef_table(m, "placebo"); w <- wald_robust(m, c("QG", "Q1", "Q2"))
  data.table(window_start = bdays[i], window_end = bdays[i + 27], registrations = d[QG + Q1 + Q2 == 1, sum(ev)],
             HR_QG = s[term == "QG"]$HR, HR_Q1 = s[term == "Q1"]$HR, HR_Q2 = s[term == "Q2"]$HR, W = w$W, p = w$p)
}, mc.cores = N_CORES))
save_csv(plac3, "placebo_structure.csv")
w_obs <- wald_robust(mods$M2, win3)$W; hr_p1 <- exp(coef(mods$M2)["P1"])
save_csv(data.table(blocks = nrow(plac3), W_observed = w_obs, W_median = median(plac3$W), W_max = max(plac3$W),
  W_at_least_observed = sum(plac3$W >= w_obs), significant_5pct = sum(plac3$p < .05),
  drop_and_recovery = sum(plac3$HR_QG <= hr_g & plac3$HR_Q1 >= hr_p1),
  drop_then_rise = sum(plac3$HR_QG < 1 & plac3$HR_Q1 > 1)), "placebo_structure_summary.csv")

# ---- E. Delay and retention under M2, M3 and M5; horizons; bootstrap diagnostics (Table 5) ----
model_vars <- list(M2 = win3, M3 = c(win3, "A"), M5 = c(win3, "A", "Q24", "Q25"))
HOR <- c(30, 60, 90)
summarise2 <- function(beta, bh, E, extra = FALSE) {
  f <- merge(predict_E(beta, bh, E), E[, .(eid, u)], by = "eid"); nE <- nrow(E)
  Rr <- f[, .(R = sum(financed * D)), by = cal]
  fr <- Rr$R[match(cal_grid, Rr$cal)]; fr[is.na(fr)] <- 0; fr <- fr / sum(E$financed)
  o <- c(D_tau = f[, sum(D)] / nE, sapply(HOR, function(h) f[t < u + h, sum(D)] / nE),
         D_cutoff = f[cal < CUT, sum(D)] / nE, Rmax = max(fr), area = sum(fr), R_cutoff = fr[cal_grid == CUT])
  names(o)[2:4] <- paste0("D_h", HOR)
  if (extra) o <- c(o, D_G = predict_E(beta, bh, E, attrib = "G")[, sum(D)] / nE,
                       D_GP1 = predict_E(beta, bh, E, attrib = c("G", "P1"))[, sum(D)] / nE)
  o
}
point <- rbindlist(lapply(names(model_vars), function(k) {
  be <- coef(mods[[k]]); r <- summarise2(be, breslow(be, long, vars = model_vars[[k]]), E1, extra = TRUE)
  data.table(model = k, quantity = names(r), estimate = as.numeric(r))
}))
save_csv(data.table(horizon = c(HOR, "cutoff"), contracts_limited_by_tau = c(sapply(HOR, function(h) E1[, sum(tau < u + h)]),
                    E1[, sum(sign_date + tau < CUT)]), contracts = nrow(E1)), "horizons_info.csv")

dev_list <- sort(unique(long$dev))
long_by_dev2 <- split(long[, .(dev, batch, start, stop, ev, cal, lfin, ltv, G, P1, P2, A, Q24, Q25)], by = "dev", keep.by = TRUE)
c_by_dev <- split(cdat, by = "dev", keep.by = TRUE)
boot2 <- function(seed) {
  set.seed(seed)                                    # same seeds and same draws as in 01_main_analysis.R
  s <- sample(dev_list, length(dev_list), replace = TRUE)
  lb <- rbindlist(lapply(seq_along(s), function(k) copy(long_by_dev2[[s[k]]])[, dev := paste0(dev, "#", k)]))
  lb[, stratum := paste(dev, batch, sep = "|")]
  cb <- rbindlist(lapply(seq_along(s), function(k) copy(c_by_dev[[s[k]]])[, `:=`(dev = paste0(dev, "#", k), eid = paste0(id, "#", k))]))
  cb[, stratum := paste(dev, batch, sep = "|")]
  Eb <- make_E(cb, lb)
  evs <- lb[, .(ev_G = sum(ev * G), ev_P1 = sum(ev * P1), ev_P2 = sum(ev * P2), ev_A = sum(ev * A))]
  rbindlist(lapply(names(model_vars), function(k) {
    warn <- character(0)
    f <- as.formula(paste("Surv(start, stop, ev) ~", paste(model_vars[[k]], collapse = " + "), "+ lfin + ltv + strata(stratum)"))
    m <- tryCatch(withCallingHandlers(coxph(f, data = lb, ties = "efron"),
                  warning = function(w) { warn <<- c(warn, conditionMessage(w)); invokeRestart("muffleWarning") }),
                  error = function(e) NULL)
    base <- data.table(seed = seed, model = k, evs, nE = nrow(Eb), has_warning = length(warn) > 0,
                       warning_text = paste(warn, collapse = " | "))
    if (is.null(m) || any(!is.finite(coef(m)))) return(cbind(base, valid = FALSE))
    be <- coef(m)
    r <- if (nrow(Eb) > 0) summarise2(be, breslow(be, lb, vars = model_vars[[k]]), Eb, extra = TRUE) else NULL
    cbind(base, valid = TRUE, iter = m$iter, b_G = be["G"], b_P1 = be["P1"], b_P2 = be["P2"],
          b_A = if ("A" %in% names(be)) be["A"] else NA_real_, if (!is.null(r)) as.data.table(as.list(r)))
  }), fill = TRUE)
}
B <- 1000
bt2 <- rbindlist(mclapply(20261206 + seq_len(B), boot2, mc.cores = N_CORES, mc.preschedule = FALSE), fill = TRUE)
save_csv(bt2, "bootstrap_replicates_m2_m3_m5.csv")

qq <- function(x) quantile(x, c(.025, .975), na.rm = TRUE)
quants <- c("D_tau", paste0("D_h", HOR), "D_cutoff", "D_G", "D_GP1", "Rmax", "area", "R_cutoff")
ci <- function(d, label) rbindlist(lapply(names(model_vars), function(k) rbindlist(lapply(quants, function(v) {
  x <- d[model == k & valid == TRUE][[v]]
  data.table(replicates = label, model = k, quantity = v, lcl = qq(x)[1], ucl = qq(x)[2], n = sum(!is.na(x))) }))))
# "stable" replicates: no convergence warning in any of the three models and at least 5 registrations in window P2
stable <- bt2[, .(ok = all(valid) && !any(has_warning) && ev_P2[1] >= 5), by = seed][ok == TRUE, seed]
res <- merge(point, rbind(ci(bt2, "all"), ci(bt2[seed %in% stable], "stable")), by = c("model", "quantity"))
money <- c("Rmax", "area", "R_cutoff")                     # fractions of the exposed value -> reais
res[quantity %in% money, `:=`(estimate = estimate * Vtot, lcl = lcl * Vtot, ucl = ucl * Vtot)]
save_csv(res, "delay_by_specification.csv")

hr_ci <- function(d, label) rbindlist(lapply(names(model_vars), function(k) rbindlist(lapply(c("b_G", "b_P1", "b_P2"), function(v) {
  x <- d[model == k & valid == TRUE][[v]]
  data.table(replicates = label, model = k, term = sub("b_", "", v), sd = sd(x), min = min(x), max = max(x),
             HR_lcl = exp(qq(x)[1]), HR_ucl = exp(qq(x)[2]), n = length(x)) }))))
save_csv(rbind(hr_ci(bt2, "all"), hr_ci(bt2[seed %in% stable], "stable")), "bootstrap_coefficients_m2_m3_m5.csv")
m2b <- bt2[model == "M2"]
prev <- fread("results/bootstrap_replicates.csv")             # M2 bootstrap of 01_main_analysis.R (same seeds)
save_csv(data.table(B = B, valid_M2 = sum(m2b$valid), valid_M3 = bt2[model == "M3", sum(valid)], valid_M5 = bt2[model == "M5", sum(valid)],
  warnings_M2 = sum(m2b$has_warning), warnings_M3 = bt2[model == "M3", sum(has_warning)], warnings_M5 = bt2[model == "M5", sum(has_warning)],
  iter_max_M2 = max(m2b$iter, na.rm = TRUE), ev_P2_min = min(m2b$ev_P2), ev_P2_q05 = quantile(m2b$ev_P2, .05),
  ev_P2_median = median(m2b$ev_P2), ev_P2_max = max(m2b$ev_P2), ev_P2_zero = sum(m2b$ev_P2 == 0), ev_P2_below_5 = sum(m2b$ev_P2 < 5),
  ev_G_min = min(m2b$ev_G), ev_G_median = median(m2b$ev_G), ev_P1_min = min(m2b$ev_P1),
  b_P2_min = min(m2b$b_P2, na.rm = TRUE), b_P2_below_minus_5 = sum(m2b$b_P2 < -5, na.rm = TRUE),
  stable_replicates = length(stable),
  sd_P2_all = sd(m2b$b_P2), sd_P2_no_warning = sd(m2b[has_warning == FALSE]$b_P2), sd_P2_stable = sd(m2b[seed %in% stable]$b_P2),
  b_P2_max_with_warning = max(m2b[has_warning == TRUE]$b_P2), ev_P2_max_with_warning = max(m2b[has_warning == TRUE]$ev_P2),
  max_diff_vs_main_bootstrap = if (nrow(prev) == sum(m2b$valid))
    max(abs(as.matrix(prev[, .(G, P1, P2)]) - as.matrix(m2b[valid == TRUE, .(b_G, b_P1, b_P2)]))) else NA_real_,
  max_diff_delay_vs_main_bootstrap = if (nrow(prev) == sum(m2b$valid))
    max(abs(prev$delay_GP1P2 - m2b[valid == TRUE]$D_tau), na.rm = TRUE) else NA_real_),
  "bootstrap_diagnostics.csv")
save_session_info("sessionInfo_02_additional.txt")
cat("Done.\n")
