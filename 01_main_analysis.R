# =============================================================================
# Strike of Caixa Econômica Federal employees and time to registration of
# housing finance contracts: an application of the Cox model with
# time-dependent covariates
# EST5507 - Regression Models (course paper)
#
# 01_main_analysis.R - data preparation, Cox models M0-M5, diagnostics, predicted
# delay and retained value, reference models and development-level bootstrap.
#
# Input   : ECN_completa.xlsx (sheet "Base") and ECN.xlsx (sheets "Unidades em
#           Construção" and "Unidades Entregues"), data extraction of 2026-10-20.
#           The data are confidential and are not distributed (see data/README.md).
# Output  : results/*.csv (read by 04_figures.py and reported in the paper);
#           results/private/ (contract-level files and the key between development
#           names and the codes D01-D44 used in the outputs; not published).
# Usage   : Rscript 01_main_analysis.R [data_dir]       (default data_dir: data)
#           Run from the repository root.
# Packages: survival (3.8-12), readxl, dplyr, data.table, splines, parallel.
# Runtime : about 5 minutes with 12 cores (the bootstrap is the slowest part); about
#           30 minutes on Windows, where mclapply runs serially. Results do not depend
#           on the number of cores, because each bootstrap replicate has its own seed.
# =============================================================================
suppressPackageStartupMessages({
  library(survival); library(readxl); library(dplyr); library(data.table)
  library(splines); library(parallel)
})
args <- commandArgs(trailingOnly = TRUE)
data_dir <- if (length(args)) args[1] else "data"
base_file    <- list.files(data_dir, "^ECN_completa\\.xlsx$", recursive = TRUE, full.names = TRUE)[1]
history_file <- list.files(data_dir, "^ECN\\.xlsx$", recursive = TRUE, full.names = TRUE)[1]
stopifnot(!is.na(base_file), !is.na(history_file))
dir.create(file.path("results", "private"), recursive = TRUE, showWarnings = FALSE)
save_csv <- function(x, name) fwrite(as.data.table(x), file.path("results", name))
save_session_info <- function(name) {          # R and package versions, without local library paths
  si <- capture.output(sessionInfo())
  writeLines(sub("^([A-Za-z/]+:\\s*)/\\S*/", "\\1", si), file.path("results", name))
}
N_CORES <- if (.Platform$OS.type == "windows") 1 else max(1, min(12, detectCores() - 2))

G0  <- as.Date("2026-09-10"); G1 <- as.Date("2026-09-29")   # strike
CUT <- as.Date("2026-10-20")                                # cutoff (data extraction) date
# time-dependent windows: strike (G), post-strike weeks (P1, P2), pre-strike (A) and placebo
# windows on the same calendar dates of 2024 and 2025 (Q24, Q25)
win_dates <- list(G   = c("2026-09-10", "2026-09-29"), P1  = c("2026-09-30", "2026-10-06"),
                  P2  = c("2026-10-07", "2026-10-20"), A   = c("2026-08-21", "2026-09-09"),
                  Q24 = c("2024-09-10", "2024-09-29"), Q25 = c("2025-09-10", "2025-09-29"))
in_window <- function(x, a, z) as.integer(x >= as.Date(a) & x <= as.Date(z))

# ---- 1. Contract-level data ----------------------------------------------------
b <- read_excel(base_file, sheet = "Base", guess_max = 10000)
names(b) <- c("contract", "dev", "sign_date", "reg_date", "financed", "appraisal", "strike_old_label", "event",
              "end_date", "days", "strike_days", "phase", "alert")   # the 13 columns of sheet "Base", in order
b <- b |> mutate(sign_date = as.Date(sign_date), reg_date = as.Date(reg_date), end_date = as.Date(end_date),
                 id = row_number(), ltv = financed / appraisal, lfin = log(financed))
stopifnot(all(b$days == as.numeric(b$end_date - b$sign_date)), all(b$end_date[b$event == 0] == CUT))

# Development names are confidential: the published outputs identify developments by the codes
# D01-D44 (rank of the name in R's default sort order). The key stays in results/private/.
dev_names <- sort(unique(b$dev))
dev_code <- function(x) sprintf("D%02d", match(x, dev_names))
save_csv(data.table(code = dev_code(dev_names), development = dev_names), "private/development_codes.csv")

# first contract of each development in the full ECN history (since 2021)
cons  <- suppressWarnings(read_excel(history_file, sheet = "Unidades em Constru\u00e7\u00e3o", guess_max = 10000))
deliv <- read_excel(history_file, sheet = "Unidades Entregues")
launch <- bind_rows(data.frame(dev = cons$Empreendimento,  dt = as.Date(cons$`Data de Assinatura`)),
                    data.frame(dev = deliv$Empreendimento, dt = as.Date(deliv$`Data de Assinatura`))) |>
  filter(!is.na(dev), !is.na(dt)) |> group_by(dev) |> summarise(launch_date = min(dt), .groups = "drop")
# launch batch: contracts signed up to 30 days after the development's first contract
b <- b |> left_join(launch, by = "dev") |>
  mutate(dev_age = as.numeric(sign_date - launch_date), batch = as.integer(dev_age <= 30),
         stratum = paste(dev, batch, sep = "|"))
# developments launched in Jul-Aug 2026, still without any registration
new_devs <- b |> group_by(dev) |> summarise(first_sign = min(sign_date), nreg = sum(event)) |>
  filter(first_sign >= as.Date("2026-07-01"), nreg == 0) |> pull(dev)
b <- b |> mutate(new_dev = as.integer(dev %in% new_devs),
                 expo   = as.integer(sign_date <= G1 & end_date >= G0),          # fixed strike-exposure indicator
                 expo24 = as.integer(sign_date <= as.Date(win_dates$Q24[2]) & end_date >= as.Date(win_dates$Q24[1])),
                 expo25 = as.integer(sign_date <= as.Date(win_dates$Q25[2]) & end_date >= as.Date(win_dates$Q25[1])))

# ---- 2. Business-day calendar and counting-process data ----------------------
easter <- function(y) {  # Meeus/Jones/Butcher algorithm
  a <- y %% 19; b_ <- y %/% 100; c_ <- y %% 100; d <- b_ %/% 4; e <- b_ %% 4; f <- (b_ + 8) %/% 25
  g <- (b_ - f + 1) %/% 3; h <- (19 * a + b_ - d - g + 15) %% 30; i <- c_ %/% 4; k <- c_ %% 4
  l <- (32 + 2 * e + 2 * i - h - k) %% 7; m <- (a + 11 * h + 22 * l) %/% 451
  as.Date(sprintf("%d-%02d-%02d", y, (h + l - 7 * m + 114) %/% 31, ((h + l - 7 * m + 114) %% 31) + 1))
}
# fixed-date holidays (national dates and the São Paulo state holiday of 9 July), Carnival Monday
# and Tuesday, Good Friday and Corpus Christi
holidays <- do.call(c, lapply(2024:2028, function(y) {
  E <- easter(y)
  c(as.Date(paste0(y, c("-01-01", "-04-21", "-05-01", "-07-09", "-09-07", "-10-12", "-11-02", "-11-15", "-11-20", "-12-25"))),
    E - 48, E - 47, E - 2, E + 60)
}))
is_bd <- function(d) !(as.POSIXlt(d)$wday %in% c(0, 6)) & !(d %in% holidays)
cal_all <- seq(min(b$sign_date), CUT, by = "day")
bd_check <- data.table(registrations_on_non_business_days = sum(!is_bd(b$reg_date[b$event == 1])),
                       signings_on_non_business_days = sum(!is_bd(b$sign_date)),
                       business_days_in_period = sum(is_bd(cal_all)))
stopifnot(bd_check$registrations_on_non_business_days == 0)

# one row per contract and pending business day: interval (k-1, k], calendar date a_i + k
b0 <- as.data.table(b)[days > 0]                 # the 2 contracts signed on the cutoff date have no follow-up
long <- b0[rep(seq_len(.N), days), .(id, dev, batch, stratum, new_dev, sign_date, days, event, lfin, ltv, financed,
                                     expo, expo24, expo25)]
long[, stop := seq_len(.N), by = id]
long[, `:=`(start = stop - 1L, cal = sign_date + stop)]
long[, ev := as.integer(event == 1 & stop == days)]
long <- long[is_bd(cal)]
stopifnot(sum(long$ev) == sum(b0$event))
for (w in names(win_dates)) set(long, j = w, value = in_window(long$cal, win_dates[[w]][1], win_dates[[w]][2]))

# ---- 3. Exploratory analysis ---------------------------------------------------
km_table <- function(sf) { s <- summary(sf)$table; if (is.null(dim(s))) s <- t(s); s[, c("records", "events", "median", "0.95LCL", "0.95UCL"), drop = FALSE] }
# Table 1 and descriptive statistics quoted in the text
desc <- data.table(
  item = c("contracts", "developments", "strata", "strata_with_registration", "registered", "pending",
           "signing_min", "signing_max", "launch_batch", "new_development_contracts", "pending_in_new_developments",
           "pending_over_90_days", "registrations_during_strike", "signings_during_strike", "exposed_to_strike",
           "km_median", "km_median_lcl", "km_median_ucl", "km_q1", "km_q3", "km_q90",
           "median_days_registered", "max_days_registered", "counting_process_rows",
           "financed_median", "financed_q1", "financed_q3", "appraisal_median", "ltv_median", "ltv_q1", "ltv_q3",
           "spearman_days_financed", "spearman_days_ltv"),
  value = {
    km <- survfit(Surv(days, event) ~ 1, data = b); qk <- quantile(km, c(.25, .5, .75, .9))$quantile
    rg <- b[b$event == 1, ]
    c(nrow(b), n_distinct(b$dev), n_distinct(b$stratum), long[, sum(ev), by = stratum][V1 > 0, .N],
      sum(b$event), sum(b$event == 0), as.character(min(b$sign_date)), as.character(max(b$sign_date)),
      sum(b$batch), sum(b$new_dev), sum(b$event == 0 & b$new_dev == 1), sum(b$event == 0 & b$days > 90),
      sum(b$event == 1 & b$reg_date >= G0 & b$reg_date <= G1), sum(b$sign_date >= G0 & b$sign_date <= G1), sum(b$expo),
      km_table(km)[1, "median"], km_table(km)[1, "0.95LCL"], km_table(km)[1, "0.95UCL"], qk[1], qk[3], qk[4],
      median(rg$days), max(rg$days), nrow(long),
      median(b$financed), quantile(b$financed, .25), quantile(b$financed, .75), median(b$appraisal), median(b$ltv),
      quantile(b$ltv, .25), quantile(b$ltv, .75),
      round(cor(rg$days, rg$financed, method = "spearman"), 3), round(cor(rg$days, rg$ltv, method = "spearman"), 3))
  })
save_csv(desc, "descriptives.csv"); save_csv(bd_check, "business_day_check.csv")

# groups of contracts for the Kaplan-Meier curves (Figure 2a)
b <- b |> mutate(group = factor(case_when(new_dev == 1 ~ "New (Jul-Aug 2026)", batch == 1 ~ "Launch batch", TRUE ~ "Other contracts"),
                                levels = c("Other contracts", "Launch batch", "New (Jul-Aug 2026)")))
kmg <- survfit(Surv(days, event) ~ group, data = b)
skg <- summary(kmg, censored = TRUE)
save_csv(data.table(group = sub("group=", "", as.character(skg$strata)), time = skg$time, surv = skg$surv,
                    lcl = skg$lower, ucl = skg$upper), "km_groups.csv")
mg <- km_table(kmg); save_csv(data.table(group = sub("group=", "", rownames(mg)), mg), "km_group_medians.csv")
save_csv(b |> group_by(group) |> summarise(n = n(), registered = sum(event), max_follow_up = max(days)), "group_summary.csv")
# Kaplan-Meier median by development (Figure 2b)
kme <- survfit(Surv(days, event) ~ dev, data = b |> filter(new_dev == 0))
me <- km_table(kme)
save_csv(data.table(development = dev_code(sub("dev=", "", rownames(me))), n = me[, "records"], registrations = me[, "events"],
                    median = me[, "median"]), "development_medians.csv")
# composition of the controls by signing period
b <- b |> mutate(period = case_when(sign_date < as.Date("2025-01-01") ~ "2024", sign_date < as.Date("2026-01-01") ~ "2025",
                                    sign_date < as.Date("2026-07-01") ~ "2026 (Jan-Jun)", TRUE ~ "2026 (Jul-Oct)"))
save_csv(b |> group_by(period) |> summarise(n = n(), financed_median = median(financed), ltv_median = median(ltv), batch_share = mean(batch)),
         "controls_by_period.csv")
save_csv(b |> group_by(expo) |> summarise(n = n(), financed_median = median(financed), ltv_median = median(ltv)), "controls_by_exposure.csv")
# daily series (Figure 1)
daily <- long[cal >= as.Date("2026-07-01"), .(registrations = sum(ev), pending_established = sum(new_dev == 0),
                                              pending_new = sum(new_dev == 1)), by = .(date = cal)][order(date)]
save_csv(daily, "daily_series.csv")
# crude rates by calendar window (Table A.1): registrations per 1,000 pending contracts per business day
rate_windows <- list(`Reference (2026-06-01 to 2026-08-20)` = c("2026-06-01", "2026-08-20"), `Pre-strike` = win_dates$A,
                     Strike = win_dates$G, `Post-strike 1` = win_dates$P1, `Post-strike 2` = win_dates$P2,
                     `Placebo 2024` = win_dates$Q24, `Placebo 2025` = win_dates$Q25)
rates <- rbindlist(lapply(names(rate_windows), function(w) {
  s <- long[cal >= as.Date(rate_windows[[w]][1]) & cal <= as.Date(rate_windows[[w]][2])]
  rbindlist(lapply(list(all = s, established = s[new_dev == 0]), function(x)
    data.table(window = w, business_days = uniqueN(x$cal), mean_pending = nrow(x) / uniqueN(x$cal),
               registrations = sum(x$ev), rate_per_1000 = 1000 * sum(x$ev) / nrow(x))), idcol = "group")
}))
save_csv(rates, "crude_rates_by_window.csv")

# ---- 4. Main model (Section 2.2) and extended versions -------------------------
# stratified Cox model (strata: development x launch batch), Efron ties, cluster-robust variance by development
fit_cox <- function(rhs, data = long, ties = "efron", stratified = TRUE)
  coxph(as.formula(paste("Surv(start, stop, ev) ~", rhs, if (stratified) "+ strata(dev, batch)" else "")),
        data = data, cluster = dev, ties = ties)
coef_table <- function(m, model) {
  s <- summary(m)$coefficients; se <- s[, "robust se"]
  data.table(model = model, term = rownames(s), coef = s[, "coef"], se_robust = se, se_model = s[, "se(coef)"],
             HR = exp(s[, "coef"]), lcl = exp(s[, "coef"] - qnorm(.975) * se), ucl = exp(s[, "coef"] + qnorm(.975) * se),
             p = 2 * pnorm(-abs(s[, "coef"] / se)))
}
wald_robust <- function(m, vars) {
  bb <- coef(m)[vars]; V <- vcov(m)[vars, vars, drop = FALSE]       # vcov() = robust variance
  W <- as.numeric(t(bb) %*% solve(V) %*% bb)
  data.table(terms = paste(vars, collapse = "+"), W = W, df = length(vars), p = pchisq(W, length(vars), lower.tail = FALSE))
}
mods <- list(M0 = fit_cox("lfin + ltv"), M1 = fit_cox("G + lfin + ltv"), M2 = fit_cox("G + P1 + P2 + lfin + ltv"),
             M3 = fit_cox("G + P1 + P2 + A + lfin + ltv"), M4 = fit_cox("G + P1 + P2 + Q24 + Q25 + lfin + ltv"),
             M5 = fit_cox("G + P1 + P2 + A + Q24 + Q25 + lfin + ltv"))
m_main <- mods$M2
save_csv(rbindlist(lapply(names(mods), function(k) coef_table(mods[[k]], k))), "model_estimates.csv")
save_csv(rbindlist(list(
  cbind(model = "M1 vs M0", wald_robust(mods$M1, "G")),
  cbind(model = "M2 vs M1", wald_robust(mods$M2, c("P1", "P2"))),
  cbind(model = "M2 joint", wald_robust(mods$M2, c("G", "P1", "P2"))),
  cbind(model = "M3 vs M2", wald_robust(mods$M3, "A")),
  cbind(model = "M4 vs M2", wald_robust(mods$M4, c("Q24", "Q25"))),
  cbind(model = "M5 vs M2", wald_robust(mods$M5, c("A", "Q24", "Q25"))))), "wald_tests.csv")
save_csv(rbindlist(lapply(names(mods), function(k) { m <- mods[[k]]
  data.table(model = k, terms = paste(names(coef(m)), collapse = "+"), p = length(coef(m)), loglik = m$loglik[2],
             AIC = -2 * m$loglik[2] + 2 * length(coef(m)), events = m$nevent) })), "model_aic.csv")
save_csv(data.table(n_rows = m_main$n, events = m_main$nevent, concordance = m_main$concordance["concordance"]), "main_model_info.csv")
save_csv(coef_table(fit_cox("G + P1 + P2"), "M2 without controls"), "sensitivity_no_controls.csv")

# ---- 5. Diagnostics ----------------------------------------------------------------
# 5.1 proportional hazards: Grambsch-Therneau test
zph <- cox.zph(m_main, transform = "km")
save_csv(data.table(term = rownames(zph$table), zph$table), "zph_main.csv")
m_batch <- coxph(Surv(start, stop, ev) ~ G + P1 + P2 + lfin + ltv + batch + strata(dev), data = long, cluster = dev, ties = "efron")
z_batch <- cox.zph(m_batch, transform = "km")
save_csv(data.table(term = rownames(z_batch$table), z_batch$table, HR_batch = exp(coef(m_batch)["batch"])), "zph_batch_as_covariate.csv")
# scaled Schoenfeld residuals against time (log scale) for G and lfin, with a smoothed curve
zl2 <- cox.zph(m_main, transform = "log")
sch_smooth <- rbindlist(lapply(c("G", "lfin"), function(v) {
  j <- which(colnames(zl2$y) == v); ok <- !is.na(zl2$y[, j])   # NA: strata in which the covariate does not vary
  xx <- zl2$x[ok]; yy <- zl2$y[ok, j]
  px <- seq(min(xx), max(xx), length = 60); lm_ <- ns(c(px, xx), df = 4, intercept = TRUE)
  pm <- lm_[1:60, ]; xm <- lm_[-(1:60), ]; qx <- qr(xm); yh <- pm %*% qr.coef(qx, yy)
  bk <- backsolve(qx$qr[1:4, 1:4], diag(4)); xtx <- bk %*% t(bk)   # same smoother as plot.cox.zph (df = 4)
  se <- sqrt(zl2$var[j, j] * (((pm %*% xtx) * pm) %*% rep(1, 4)))
  data.table(term = v, time = exp(px), beta_t = as.numeric(yh), lcl = as.numeric(yh - 2 * se), ucl = as.numeric(yh + 2 * se),
             beta = coef(m_main)[v])
}))
save_csv(sch_smooth, "schoenfeld_smooth.csv")
save_csv(data.table(time = exp(zl2$x), G = zl2$y[, "G"], lfin = zl2$y[, "lfin"]), "schoenfeld_points.csv")
# effect of lfin varying with time: gamma(t) = gamma + theta * log(t)
long[, lfin_logt := lfin * log(stop)]
m_tv <- fit_cox("G + P1 + P2 + lfin + lfin_logt + ltv")
save_csv(rbind(coef_table(m_tv, "lfin*log(t)"), coef_table(fit_cox("G + P1 + P2 + lfin + ltv", ties = "breslow"), "Breslow")),
         "sensitivity_lfin_time_breslow.csv")
save_csv(data.table(term = rownames(cox.zph(m_tv, transform = "km")$table), cox.zph(m_tv, transform = "km")$table), "zph_lfin_time.csv")
# 5.2 functional form: P-splines and martingale residuals
m_ps <- coxph(Surv(start, stop, ev) ~ G + P1 + P2 + pspline(lfin, df = 3) + pspline(ltv, df = 3) + strata(dev, batch),
              data = long, ties = "efron")
pst <- summary(m_ps)$coefficients
save_csv(data.table(term = rownames(pst), chisq = pst[, "Chisq"], df = pst[, "DF"], p = pst[, "p"]), "pspline_test.csv")
strata_with_event <- long[, .(e = sum(ev)), by = stratum][e > 0, stratum]
mart_resid <- function(rhs) { m <- fit_cox(rhs); r <- residuals(m, type = "martingale", collapse = long$id)
  data.table(id = as.integer(names(r)), mres = as.numeric(r)) }
mt <- merge(mart_resid("G + P1 + P2 + ltv")[, .(id, mres_without_lfin = mres)],
            mart_resid("G + P1 + P2 + lfin")[, .(id, mres_without_ltv = mres)], by = "id")
mt <- merge(mt, as.data.table(b)[, .(id, lfin, ltv, stratum)], by = "id")[stratum %in% strata_with_event]
# mean residual by covariate decile (deciles formed by rank, to split the ties at 0.80)
decile_means <- function(x, y, v) { g <- ceiling(10 * rank(x, ties.method = "first") / length(x))
  data.table(var = v, x = x, y = y, g = g)[, .(x_median = median(x), mean = mean(y), se = sd(y) / sqrt(.N), n = .N),
                                            by = .(var, g)][order(g)] }
save_csv(mt[, .(lfin, ltv, mres_without_lfin, mres_without_ltv)], "private/martingale_points.csv")
save_csv(rbind(decile_means(mt$lfin, mt$mres_without_lfin, "lfin"), decile_means(mt$ltv, mt$mres_without_ltv, "ltv")),
         "martingale_deciles.csv")
# 5.3 overall fit: Cox-Snell residuals
rm_ <- residuals(m_main, type = "martingale", collapse = long$id)
cs <- merge(data.table(id = as.integer(names(rm_)), mres = as.numeric(rm_)), as.data.table(b)[, .(id, event, stratum)],
            by = "id")[stratum %in% strata_with_event]
cs[, r := event - mres]
kcs <- survfit(Surv(r, event) ~ 1, data = cs)
save_csv(data.table(r = kcs$time, H = -log(kcs$surv))[is.finite(H)], "coxsnell.csv")
save_csv(data.table(n = nrow(cs), r_above_4_5 = sum(cs$r > 4.5)), "coxsnell_tail.csv")
# 5.4 influence: leaving out one development at a time
devs <- sort(unique(long$dev))
loo <- rbindlist(mclapply(devs, function(e) {
  m <- coxph(Surv(start, stop, ev) ~ G + P1 + P2 + lfin + ltv + strata(dev, batch), data = long[dev != e], ties = "efron")
  data.table(development = dev_code(e), G = coef(m)["G"], P1 = coef(m)["P1"], P2 = coef(m)["P2"],
             registrations = sum(long[dev == e]$ev), registrations_strike = sum(long[dev == e & G == 1]$ev),
             days_at_risk_strike = nrow(long[dev == e & G == 1]))
}, mc.cores = N_CORES))
save_csv(loo, "influence_by_development.csv")

# ---- 6. Prediction: delay in days (eq. 8) and retained value (eq. 9) -----------
zbar <- c(lfin = mean(b0$lfin), ltv = mean(b0$ltv))   # centring of the controls (does not change the predictions)
window_matrix <- function(d) cbind(G = in_window(d, win_dates$G[1], win_dates$G[2]), P1 = in_window(d, win_dates$P1[1], win_dates$P1[2]),
                                   P2 = in_window(d, win_dates$P2[1], win_dates$P2[2]))
lp_controls <- function(beta, lfin, ltv) beta["lfin"] * (lfin - zbar["lfin"]) + beta["ltv"] * (ltv - zbar["ltv"])
# Breslow estimator: jumps of the baseline cumulative hazard by stratum and time
breslow <- function(beta, dat, vars = c("G", "P1", "P2"), scol = "stratum") {
  lp <- lp_controls(beta, dat$lfin, dat$ltv) + as.numeric(as.matrix(dat[, vars, with = FALSE]) %*% beta[vars])
  bh <- data.table(stratum = dat[[scol]], t = dat$stop, ev = dat$ev, w = exp(lp))[, .(d = sum(ev), S0 = sum(w)), by = .(stratum, t)]
  bh[d > 0, .(stratum, t, dL = d / S0)]
}
# set E: contracts exposed to the strike in strata with registrations; horizon tau = largest registration time in the stratum
make_E <- function(cd, ld) {
  tmax <- ld[ev == 1, .(tau = max(stop)), by = stratum]
  E <- merge(cd[expo == 1 & days > 0], tmax, by = "stratum")
  E[, u := pmax(0, as.numeric(G0 - sign_date) - 1)]      # pending up to day u; first exposed day = u + 1
  E[u < tau]
}
# conditional survival curves in the two scenarios; 'attrib' = windows attributed to the strike
# (set to zero in the scenario without the strike)
predict_E <- function(beta, bh, E, attrib = c("G", "P1", "P2"), scol = "stratum", lp1_fun = NULL, lp0_fun = NULL) {
  gr <- E[, .(t = (u + 1):tau), by = c("eid", scol, "sign_date", "u", "tau", "lfin", "ltv")]
  setnames(gr, scol, "stratum"); gr[, cal := sign_date + t]; gr <- gr[is_bd(cal)]
  gr <- merge(gr, bh, by = c("stratum", "t"))
  ctrl <- lp_controls(beta, gr$lfin, gr$ltv)
  if (is.null(lp1_fun)) {
    W <- window_matrix(gr$cal); keep <- setdiff(c("G", "P1", "P2"), attrib)
    lp1 <- ctrl + as.numeric(W %*% beta[c("G", "P1", "P2")])
    lp0 <- ctrl + if (length(keep)) as.numeric(W[, keep, drop = FALSE] %*% beta[keep]) else 0
  } else { lp1 <- ctrl + lp1_fun(gr); lp0 <- ctrl + lp0_fun(gr) }
  gr[, `:=`(h1 = exp(lp1) * dL, h0 = exp(lp0) * dL)]
  setorder(gr, eid, t); gr[, `:=`(S1 = exp(-cumsum(h1)), S0 = exp(-cumsum(h0))), by = eid]
  # integral of eq. (8) in daily steps from u to tau - 1
  full <- E[, .(t = u:(tau - 1)), by = .(eid, sign_date, financed)]
  full <- merge(full, gr[, .(eid, t, S1, S0)], by = c("eid", "t"), all.x = TRUE)
  setorder(full, eid, t)
  full[, `:=`(S1 = nafill(nafill(S1, "locf"), fill = 1), S0 = nafill(nafill(S0, "locf"), fill = 1)), by = eid]
  full[, `:=`(D = S1 - S0, cal = sign_date + t)]
  full
}
cal_grid <- seq(G0 - 1, as.Date("2027-12-31"), by = "day")
summarise_pred <- function(beta, bh, E) {
  out <- lapply(list(GP1P2 = c("G", "P1", "P2"), GP1 = c("G", "P1"), G = "G"), function(a) predict_E(beta, bh, E, attrib = a))
  Dbar <- sapply(out, function(f) f[, sum(D)] / nrow(E))
  Rr <- out$GP1P2[, .(R = sum(financed * D)), by = cal]
  r_d <- Rr$R[match(cal_grid, Rr$cal)]; r_d[is.na(r_d)] <- 0
  list(Dbar = Dbar, frac = r_d / sum(E$financed), by_contract = out$GP1P2[, .(Delta = sum(D), D_tau = D[.N]), by = eid])
}
cdat <- as.data.table(b)[, .(id, eid = id, dev, batch, stratum, sign_date, days, event, lfin, ltv, financed, expo)]
E1 <- make_E(cdat, long)
beta1 <- coef(m_main); bh1 <- breslow(beta1, long)
pp <- summarise_pred(beta1, bh1, E1)
Vtot <- sum(E1$financed)
save_csv(merge(pp$by_contract, E1[, .(eid, stratum = paste(dev_code(dev), batch, sep = "|"), sign_date, u, tau, event, days, financed)],
               by = "eid"), "private/delay_by_contract.csv")
exposed_with_reg <- cdat[expo == 1 & days > 0 & stratum %in% strata_with_event]
save_csv(data.table(exposed_total = sum(b$expo), exposed_in_strata_with_registration = nrow(exposed_with_reg),
                    beyond_horizon = nrow(exposed_with_reg) - nrow(E1), E = nrow(E1), E_registered = sum(E1$event),
                    E_pending = sum(E1$event == 0), E_signed_during_strike = sum(E1$sign_date >= G0), exposed_value = Vtot,
                    Delta_min = min(pp$by_contract$Delta), Delta_max = max(pp$by_contract$Delta),
                    frac_Delta_negative = mean(pp$by_contract$Delta < 0), D_tau_mean = mean(pp$by_contract$D_tau)),
         "exposed_set_E.csv")

# ---- 7. Reference models (Section 2.3) ------------------------------------------
rdat <- as.data.table(b)[days > 0 & stratum %in% strata_with_event][, stratum_f := factor(stratum)]
cluster_vcov_lm <- function(m, cl) {   # cluster-robust (sandwich) variance for the linear model
  X <- model.matrix(m); e <- resid(m); XtXi <- solve(crossprod(X))
  meat <- Reduce(`+`, lapply(split(seq_along(e), cl), function(ix) { u <- crossprod(X[ix, , drop = FALSE], e[ix]); u %*% t(u) }))
  XtXi %*% meat %*% XtXi
}
# TR: time ratio (R1-R3); HR: hazard ratio (R4, R5)
effect_row <- function(est, se, nm, scale) data.table(term = nm, coef = est[nm], se = se[nm], effect = exp(est[nm]),
  lcl = exp(est[nm] - qnorm(.975) * se[nm]), ucl = exp(est[nm] + qnorm(.975) * se[nm]), p = 2 * pnorm(-abs(est[nm] / se[nm])),
  scale = scale)
ref <- list(); ref_models <- list()
for (pl in c(FALSE, TRUE)) {
  nms <- c("expo", if (pl) c("expo24", "expo25")); rhs <- paste(paste(nms, collapse = " + "), "+ lfin + ltv + stratum_f")
  m1 <- lm(as.formula(paste("log(days) ~", rhs)), data = rdat[event == 1]); V1 <- cluster_vcov_lm(m1, rdat[event == 1]$dev)
  m2 <- survreg(as.formula(paste("Surv(days, event) ~", rhs)), data = rdat, dist = "lognormal", cluster = dev)
  m3 <- survreg(as.formula(paste("Surv(days, event) ~", rhs)), data = rdat, dist = "weibull", cluster = dev)
  m4 <- fit_cox(paste(paste(nms, collapse = " + "), "+ lfin + ltv"))
  m5 <- fit_cox(paste("G + P1 + P2", if (pl) "+ Q24 + Q25", "+ lfin + ltv"), stratified = FALSE)
  se_sr <- function(m) sqrt(diag(vcov(m)))[names(coef(m))]
  k <- if (pl) "placebo" else "base"
  ref_models[[k]] <- list(R1 = m1, R2 = m2, R3 = m3, R4 = m4, R5 = m5)
  ref[[k]] <- rbindlist(list(
    cbind(model = "R1", effect_row(coef(m1), sqrt(diag(V1)), nms, "TR")),
    cbind(model = "R2", effect_row(coef(m2), se_sr(m2), nms, "TR")),
    cbind(model = "R3", effect_row(coef(m3), se_sr(m3), nms, "TR")),
    cbind(model = "R4", effect_row(coef(m4), sqrt(diag(vcov(m4))), nms, "HR")),
    cbind(model = "R5", effect_row(coef(m5), sqrt(diag(vcov(m5))), c("G", if (pl) c("Q24", "Q25")), "HR"))))
}
# mean delay in days, same set E and same horizon, for each reference model
param_delay <- function(m, dist, sigma) {
  nd <- copy(E1)[, stratum_f := factor(stratum, levels = levels(rdat$stratum_f))]
  tp <- if (inherits(m, "survreg")) "lp" else "response"
  mu1 <- predict(m, newdata = transform(nd, expo = 1L), type = tp); mu0 <- predict(m, newdata = transform(nd, expo = 0L), type = tp)
  S <- function(t, mu) if (dist == "lognormal") pnorm((log(t) - mu) / sigma, lower.tail = FALSE) else exp(-exp((log(t) - mu) / sigma))
  sapply(seq_len(nrow(nd)), function(i) {
    tt <- seq(max(nd$u[i], 1e-6), nd$tau[i], by = 0.25)
    d <- S(tt, mu1[i]) / S(tt[1], mu1[i]) - S(tt, mu0[i]) / S(tt[1], mu0[i])
    sum(diff(tt) * (head(d, -1) + tail(d, -1)) / 2)
  })
}
rb <- ref_models$base
b4 <- coef(rb$R4); bh4 <- breslow(b4, long, vars = "expo")
D4 <- predict_E(b4, bh4, E1, lp1_fun = function(g) rep(b4["expo"], nrow(g)), lp0_fun = function(g) rep(0, nrow(g)))[, sum(D)] / nrow(E1)
long[, one_stratum := "all"]; E1[, one_stratum := "all"]
b5 <- coef(rb$R5); bh5 <- breslow(b5, long, scol = "one_stratum")
D5 <- predict_E(b5, bh5, E1, scol = "one_stratum")[, sum(D)] / nrow(E1)
ref_delay <- data.table(model = c("R1", "R2", "R3", "R4", "R5", "M2"),
  mean_delay = c(mean(param_delay(rb$R1, "lognormal", summary(rb$R1)$sigma)), mean(param_delay(rb$R2, "lognormal", rb$R2$scale)),
                 mean(param_delay(rb$R3, "weibull", rb$R3$scale)), D4, D5, pp$Dbar["GP1P2"]))
save_csv(rbind(cbind(version = "base", ref$base), cbind(version = "placebo", ref$placebo)), "reference_effects.csv")
save_csv(ref_delay, "reference_delay_days.csv")
save_csv(data.table(n_ref = nrow(rdat), n_lm = sum(rdat$event), exposed = sum(rdat$expo), expo24 = sum(rdat$expo24),
                    expo25 = sum(rdat$expo25), sigma_lm = summary(rb$R1)$sigma, scale_lognormal = rb$R2$scale,
                    scale_weibull = rb$R3$scale), "reference_info.csv")

# ---- 8. Development-level bootstrap (B = 1,000) ---------------------------------
dev_list <- sort(unique(long$dev))
long_by_dev <- split(long[, .(dev, batch, start, stop, ev, cal, lfin, ltv, G, P1, P2)], by = "dev", keep.by = TRUE)
c_by_dev <- split(cdat, by = "dev", keep.by = TRUE)
boot_rep <- function(seed) {
  set.seed(seed)
  s <- sample(dev_list, length(dev_list), replace = TRUE)
  lb <- rbindlist(lapply(seq_along(s), function(k) copy(long_by_dev[[s[k]]])[, dev := paste0(dev, "#", k)]))
  lb[, stratum := paste(dev, batch, sep = "|")]
  cb <- rbindlist(lapply(seq_along(s), function(k) copy(c_by_dev[[s[k]]])[, `:=`(dev = paste0(dev, "#", k), eid = paste0(id, "#", k))]))
  cb[, stratum := paste(dev, batch, sep = "|")]
  m <- tryCatch(coxph(Surv(start, stop, ev) ~ G + P1 + P2 + lfin + ltv + strata(stratum), data = lb, ties = "efron"),
                error = function(e) NULL)
  if (is.null(m) || any(!is.finite(coef(m)))) return(NULL)
  be <- coef(m); Eb <- make_E(cb, lb)
  if (nrow(Eb) == 0) return(list(beta = be, Dbar = rep(NA_real_, 3), frac = rep(NA_real_, length(cal_grid)), nE = 0L))
  rp <- summarise_pred(be, breslow(be, lb), Eb)
  list(beta = be, Dbar = rp$Dbar, frac = rp$frac, nE = nrow(Eb))
}
B <- 1000
bt <- mclapply(20261206 + seq_len(B), boot_rep, mc.cores = N_CORES, mc.preschedule = FALSE)
ok <- !vapply(bt, is.null, logical(1))
bet <- do.call(rbind, lapply(bt[ok], `[[`, "beta")); Dbt <- do.call(rbind, lapply(bt[ok], `[[`, "Dbar"))
frt <- do.call(rbind, lapply(bt[ok], `[[`, "frac")); nEb <- vapply(bt[ok], `[[`, integer(1), "nE")
colnames(Dbt) <- paste0("delay_", colnames(Dbt))
save_csv(data.table(bet, Dbt, nE = nEb), "bootstrap_replicates.csv")
qq <- function(x) quantile(x, c(.025, .975), na.rm = TRUE)
save_csv(data.table(term = colnames(bet), sd_bootstrap = apply(bet, 2, sd), se_robust = sqrt(diag(vcov(m_main))),
                    se_model = sqrt(diag(m_main$naive.var)), HR = exp(beta1),
                    lcl_boot = exp(apply(bet, 2, qq)[1, ]), ucl_boot = exp(apply(bet, 2, qq)[2, ])), "bootstrap_coefficients.csv")
Rd <- pp$frac * Vtot
R_lcl <- apply(frt, 2, quantile, .025, na.rm = TRUE) * Vtot; R_ucl <- apply(frt, 2, quantile, .975, na.rm = TRUE) * Vtot
save_csv(data.table(date = cal_grid, R = Rd, lcl = R_lcl, ucl = R_ucl), "retained_value.csv")
imax <- which.max(Rd)
save_csv(data.table(
  quantity = c("mean_delay_GP1P2", "mean_delay_GP1", "mean_delay_G", "R_max", "area_R", "exposed_value"),
  estimate = c(pp$Dbar, Rd[imax], sum(Rd), Vtot),
  lcl = c(apply(Dbt, 2, qq)[1, ], qq(apply(frt, 1, max) * Vtot)[1], qq(rowSums(frt) * Vtot)[1], NA),
  ucl = c(apply(Dbt, 2, qq)[2, ], qq(apply(frt, 1, max) * Vtot)[2], qq(rowSums(frt) * Vtot)[2], NA),
  date = c(NA, NA, NA, as.character(cal_grid[imax]), NA, NA)), "delay_retained_value.csv")
save_csv(data.table(B = B, valid_replicates = sum(ok), nE_min = min(nEb), nE_max = max(nEb)), "bootstrap_info.csv")
save_session_info("sessionInfo_01_main.txt")
cat("Done:", sum(ok), "valid bootstrap replicates.\n")
