suppressMessages({
  library(tidyverse); library(haven); library(lavaan); library(semTools)
  library(sandwich); library(lmtest); library(openxlsx); library(officer); library(flextable)
})

if (!l10n_info()$`UTF-8`) for (loc in c("en_US.UTF-8", "es_ES.UTF-8", "C.UTF-8"))
  if (nzchar(suppressWarnings(Sys.setlocale("LC_CTYPE", loc)))) break

args <- commandArgs(trailingOnly = TRUE)
RAIZ <- if (length(args) >= 1) args[1] else path.expand("~/Desktop")
OUT  <- if (length(args) >= 2) args[2] else file.path(RAIZ, "Salidas")
dir.create(file.path(OUT, "csv"), recursive = TRUE, showWarnings = FALSE)
set.seed(2000)

find_sav <- function(nombre) {
  hits <- list.files(RAIZ, pattern = paste0("^", nombre, "$"),
                     recursive = TRUE, full.names = TRUE, ignore.case = TRUE)
  if (length(hits) == 0) stop("No encuentro ", nombre, " dentro de ", RAIZ)
  normalizePath(hits[1])
}

fmt_p <- function(p) ifelse(is.na(p), NA, ifelse(p < .001, "<.001", sprintf("%.3f", p)))

m66  <- read_sav(find_sav("rec0111.sav"))  %>% select(CASEID, V005, V021, V022, V012, V024, V025, V106, V131)
m67  <- read_sav(find_sav("REC22312.sav")) %>% select(CASEID, V312, V3A01, V3A02, V3A04, V3A05, V315, V316)
r91  <- read_sav(find_sav("REC84_91.sav")) %>% select(CASEID, S314, S325A, S325C, S325D, S325FB, S325FJ)
r567 <- read_sav(find_sav("REC567_1.sav")) %>% select(CASEID, V632, V743A, V743B, V743C, V743D, V743E)

endes <- m67 %>%
  left_join(m66,  by = "CASEID") %>%
  left_join(r91,  by = "CASEID") %>%
  left_join(r567, by = "CASEID") %>%
  mutate(across(-CASEID, ~ as.numeric(zap_labels(.)))) %>%
  mutate(

    indigenous = case_when(V131 == 1 ~ 0L, V131 %in% c(2, 3, 4) ~ 1L),
    rural      = case_when(V025 == 1 ~ 0L, V025 == 2 ~ 1L),
    educ       = factor(V106, levels = 0:3),
    w          = V005 / 1e6
  )
cat("N fusionado:", nrow(endes), "\n")

mii_elig <- endes$V312 %in% c(1, 2, 3, 6, 11, 15)
cat("Submuestra elegible:", sum(mii_elig), "\n")

endes <- endes %>% mutate(
  ic2 = ordered(ifelse(mii_elig & V3A02 %in% 0:1, V3A02, NA), levels = 0:1),
  ic4 = ordered(ifelse(mii_elig & V3A04 %in% 0:1, V3A04, NA), levels = 0:1),
  ic5 = ordered(ifelse(mii_elig & V3A05 %in% 0:1, V3A05, NA), levels = 0:1),
  ic7 = ordered(case_when(!mii_elig ~ NA_integer_,
                          S325FB == 3 ~ 0L,
                          S325FB == 2 ~ 1L,
                          S325FB == 1 ~ 2L,
                          TRUE ~ NA_integer_), levels = 0:2),

  icfj = ordered(case_when(!mii_elig ~ NA_integer_, S325FJ == 3 ~ 0L, S325FJ == 2 ~ 1L, S325FJ == 1 ~ 2L,
                           TRUE ~ NA_integer_), levels = 0:2),
  ic4_struct = ordered(case_when(!mii_elig ~ NA_integer_,
                                 V3A04 %in% 0:1 ~ as.integer(V3A04),
                                 V3A02 == 0 ~ 0L,
                                 TRUE ~ NA_integer_), levels = 0:1)
)

IDX <- c("chisq.scaled", "df.scaled", "pvalue.scaled", "cfi.scaled", "tli.scaled",
         "rmsea.scaled", "rmsea.ci.lower.scaled", "rmsea.ci.upper.scaled", "srmr")

fit_row <- function(fit, ...) tibble(..., N = as.integer(round(lavInspect(fit, "nobs"))),
                                     as_tibble_row(round(fitMeasures(fit, IDX), 4)))

cargas <- function(fit, dim) standardizedSolution(fit) %>%
  filter(op == "=~") %>%
  transmute(dimension = dim, item = rhs, lambda = round(est.std, 3), se = round(se, 3),
            z = round(z, 2), p = fmt_p(pvalue),
            ci.lower = round(ci.lower, 3), ci.upper = round(ci.upper, 3),
            N = as.integer(round(lavInspect(fit, "nobs"))))

ic_items <- c("ic2", "ic4", "ic5", "ic7")
ic_model <- "InformedChoice =~ ic2 + ic4 + ic5 + ic7"
ic_dat   <- endes %>% filter(if_all(all_of(ic_items), ~ !is.na(.)))
cat("N modelo Informed Choice (4 items):", nrow(ic_dat), "\n")
fit_ic <- cfa(ic_model, data = ic_dat, ordered = ic_items, estimator = "WLSMV", std.lv = TRUE, sampling.weights = "w")

ic3_items <- c("ic2", "ic4", "ic5")
ic3_model <- "InformedChoice =~ ic2 + ic4 + ic5"
ic3_dat   <- endes %>% filter(if_all(all_of(ic3_items), ~ !is.na(.)))
cat("N modelo Informed Choice (3 items):", nrow(ic3_dat), "\n")
fit_ic3   <- cfa(ic3_model, data = ic3_dat, ordered = ic3_items, estimator = "WLSMV", std.lv = TRUE, sampling.weights = "w")

icfj_items <- c("ic2", "ic4", "ic5", "icfj")
icfj_model <- "InformedChoice =~ ic2 + ic4 + ic5 + icfj"
icfj_dat   <- endes %>% filter(if_all(all_of(icfj_items), ~ !is.na(.)))
fit_icfj   <- cfa(icfj_model, data = icfj_dat, ordered = icfj_items, estimator = "WLSMV", std.lv = TRUE, sampling.weights = "w")

ic_items_s <- c("ic2", "ic4_struct", "ic5", "ic7")
ic_model_s <- "InformedChoice =~ ic2 + ic4_struct + ic5 + ic7"
ic_dat_s   <- endes %>% filter(if_all(all_of(ic_items_s), ~ !is.na(.)))
fit_ic_s   <- cfa(ic_model_s, data = ic_dat_s, ordered = ic_items_s, estimator = "WLSMV", std.lv = TRUE, sampling.weights = "w")

recode_da <- function(x, tres_como = 1L) ordered(case_when(
  x %in% c(6, 9) ~ NA_integer_,
  x == 1 ~ 2L, x == 2 ~ 1L, x == 3 ~ tres_como, x %in% c(4, 5) ~ 0L,
  TRUE ~ NA_integer_), levels = 0:2)

da_items <- c("da_health", "da_bigpurch", "da_dailypurch", "da_visits", "da_food")
da_model <- "DecisionalAuthority =~ da_health + da_bigpurch + da_dailypurch + da_visits + da_food"

endes <- endes %>% mutate(
  da_health = recode_da(V743A), da_bigpurch = recode_da(V743B), da_dailypurch = recode_da(V743C),
  da_visits = recode_da(V743D), da_food = recode_da(V743E))
da_dat <- endes %>% filter(if_all(all_of(da_items), ~ !is.na(.)))
cat("N modelo Autoridad Decisional:", nrow(da_dat), "\n")
fit_da <- cfa(da_model, data = da_dat, ordered = da_items, estimator = "WLSMV", std.lv = TRUE, sampling.weights = "w")

da_crit <- da_dat %>% filter(V632 %in% c(1, 2, 3)) %>%
  mutate(v632_ord = ordered(case_when(V632 == 1 ~ 2L, V632 == 3 ~ 1L, V632 == 2 ~ 0L), levels = 0:2))
fit_crit <- cfa(paste(da_model, "\n v632_ord ~ DecisionalAuthority"), data = da_crit,
                ordered = c(da_items, "v632_ord"), estimator = "WLSMV", std.lv = TRUE, sampling.weights = "w")
crit <- standardizedSolution(fit_crit) %>% filter(op == "~")

endes_alt <- endes %>% mutate(
  da_health = recode_da(V743A, 0L), da_bigpurch = recode_da(V743B, 0L), da_dailypurch = recode_da(V743C, 0L),
  da_visits = recode_da(V743D, 0L), da_food = recode_da(V743E, 0L))
da_dat_alt <- endes_alt %>% filter(if_all(all_of(da_items), ~ !is.na(.)))
fit_da_alt <- cfa(da_model, data = da_dat_alt, ordered = da_items, estimator = "WLSMV", std.lv = TRUE, sampling.weights = "w")

ster <- endes %>% filter(V312 == 6) %>% mutate(
  asked_325 = !is.na(S325A),
  cci_arrep        = case_when(S314 == 1 ~ 1L, S314 == 0 ~ 0L),
  cci_exprop       = case_when(S325C %in% 1:4 ~ 1L, S325A == 1 | S325C == 96 ~ 0L),
  exprop_pareja    = case_when(S325C == 1 ~ 1L, asked_325 ~ 0L),
  exprop_proveedor = case_when(S325C == 2 ~ 1L, asked_325 ~ 0L),
  exprop_programa  = case_when(S325C %in% 3:4 ~ 1L, asked_325 ~ 0L),
  cci_sinalt       = case_when(S325D == 2 ~ 1L, asked_325 ~ 0L),
  cci_incentivo    = case_when(S325D == 4 ~ 1L, asked_325 ~ 0L),
  cci_condicional  = case_when(S325D == 5 ~ 1L, asked_325 ~ 0L),
  CCI_base = cci_arrep + cci_exprop,
  CCI_ext  = cci_arrep + cci_exprop + cci_sinalt + cci_incentivo + cci_condicional,

  no_info_perm = case_when(V3A01 == 0 ~ 1L, V3A01 == 1 ~ 0L),
  post1995 = V316 >= 1995
)
cat("Esterilizadas (V312 = 6):", nrow(ster), "\n")

mk_inv <- function(d, eq, partial = "", model = ic_model, items = ic_items, W = "w") measEq.syntax(
  model, data = d, ordered = items, parameterization = "delta",
  ID.fac = "std.lv", ID.cat = "Wu.Estabrook.2016", group = "g",
  group.equal = eq, group.partial = partial, return.fit = TRUE, estimator = "WLSMV", sampling.weights = W)

compare_fits <- function(f, f0) {
  fm <- fitMeasures(f, IDX); fm0 <- fitMeasures(f0, IDX)
  if (fm["df.scaled"] == fm0["df.scaled"]) {
    lrt <- list(chi = NA, df = 0, p = NA)
  } else {
    t <- lavTestLRT(f, f0, method = "satorra.2000")
    lrt <- list(chi = t[2, "Chisq diff"], df = t[2, "Df diff"], p = t[2, "Pr(>Chisq)"])
  }
  tibble(d_cfi = round(fm["cfi.scaled"] - fm0["cfi.scaled"], 4),
         d_rmsea = round(fm["rmsea.scaled"] - fm0["rmsea.scaled"], 4),
         d_chisq = round(lrt$chi, 3), d_df = lrt$df, d_p = fmt_p(lrt$p))
}

inv_row <- function(f, label, panel, model, f0 = NULL) {
  fm <- fitMeasures(f, IDX)
  out <- tibble(grouping = label, panel = panel, model = model,
                n_g0 = as.integer(round(lavInspect(f, "nobs")[1])), n_g1 = as.integer(round(lavInspect(f, "nobs")[2])),
                chisq = round(fm["chisq.scaled"], 3), df = fm["df.scaled"], p = fmt_p(fm["pvalue.scaled"]),
                cfi = round(fm["cfi.scaled"], 4), tli = round(fm["tli.scaled"], 4),
                rmsea = round(fm["rmsea.scaled"], 4), srmr = round(fm["srmr"], 4))
  if (is.null(f0)) return(mutate(out, d_cfi = NA, d_rmsea = NA, d_chisq = NA, d_df = NA, d_p = NA))
  bind_cols(out, compare_fits(f, f0))
}

inv_one <- function(grp, label) {
  sub <- function(dd) dd %>% filter(!is.na(.data[[grp]])) %>% mutate(g = factor(.data[[grp]]))
  d <- sub(ic_dat); d3 <- sub(ic3_dat); dj <- sub(icfj_dat)

  conf <- mk_inv(d, ""); full <- mk_inv(d, c("thresholds", "loadings"))
  part <- mk_inv(d, c("thresholds", "loadings"), partial = "InformedChoice=~ic7")

  conf3 <- mk_inv(d3, "", model = ic3_model, items = ic3_items)
  full3 <- mk_inv(d3, c("thresholds", "loadings"), model = ic3_model, items = ic3_items)

  confj <- mk_inv(dj, "", model = icfj_model, items = icfj_items)
  fullj <- mk_inv(dj, c("thresholds", "loadings"), model = icfj_model, items = icfj_items)
  A <- "A. Main model (4 items)"; B <- "B. Robustness (3 factual items)"; C <- "C. Robustness (3 factual items + S325FJ)"
  bind_rows(
    inv_row(conf,  label, A, "Configural"),
    inv_row(full,  label, A, "Full invariance (thresholds + loadings)", conf),
    inv_row(part,  label, A, "Partial invariance (S325FB loading free)", conf),
    inv_row(conf3, label, B, "Configural"),
    inv_row(full3, label, B, "Full invariance (thresholds + loadings)", conf3),
    inv_row(confj, label, C, "Configural"),
    inv_row(fullj, label, C, "Full invariance (thresholds + loadings)", confj)) %>%
    mutate(verdict = case_when(is.na(d_cfi) ~ "baseline",
                               d_df == 0 ~ "no test (same df as reference model)",
                               d_cfi >= -0.01 ~ "holds (dCFI >= -0.01)",
                               TRUE ~ "not supported (dCFI < -0.01)"))
}
tab_inv <- bind_rows(inv_one("indigenous", "Ethnicity (V131)"), inv_one("rural", "Residence (V025)"))

tab_s325fb <- ic_dat %>% filter(!is.na(indigenous)) %>%
  mutate(n_informed = (ic2 == "1") + (ic4 == "1") + (ic5 == "1")) %>%
  group_by(group = if_else(indigenous == 1, "Indigenous language", "Spanish"), n_informed) %>%
  summarise(n = n(), pct_good = round(100 * weighted.mean(ic7 == "2", w), 1),
            pct_regular = round(100 * weighted.mean(ic7 == "1", w), 1), pct_bad = round(100 * weighted.mean(ic7 == "0", w), 1), .groups = "drop")

ic_dat$fs_ic <- as.numeric(lavPredict(fit_ic, method = "EBM"))
ic_dat <- ic_dat %>% mutate(
  sterilised = as.integer(V312 == 6),
  method = factor(if_else(V312 == 6, "Sterilisation", "Reversible"), levels = c("Reversible", "Sterilisation")))
q1_cut <- quantile(ic_dat$fs_ic, 0.25, type = 7)
ic_dat <- ic_dat %>% mutate(q1 = fs_ic <= q1_cut, q1_strict = fs_ic < q1_cut)

p_pop <- mean(ic_dat$q1)
k_st <- sum(ic_dat$q1 & ic_dat$sterilised == 1); n_st <- sum(ic_dat$sterilised == 1)
k_rv <- sum(ic_dat$q1 & ic_dat$sterilised == 0); n_rv <- sum(ic_dat$sterilised == 0)
bt25  <- binom.test(k_st, n_st, p = 0.25, alternative = "greater")
btpop <- binom.test(k_st, n_st, p = p_pop, alternative = "greater")
pt    <- prop.test(c(k_st, k_rv), c(n_st, n_rv))

m_h3a <- lm(fs_ic ~ method, data = ic_dat)
ic3_dat <- ic3_dat %>% mutate(fs_ic = as.numeric(lavPredict(fit_ic3, method = "EBM")),
  method = factor(if_else(V312 == 6, "Sterilisation", "Reversible"), levels = c("Reversible", "Sterilisation")))
m_h3c <- lm(fs_ic ~ method, data = ic3_dat)
m_h3d <- lm(fs_ic ~ method + indigenous + rural + V012 + educ, data = ic3_dat)
m_h3b <- lm(fs_ic ~ method + indigenous + rural + V012 + educ, data = ic_dat)
tidy_lm <- function(m, model) {
  ct <- coeftest(m, vcov = vcovHC(m, type = "HC3")); ci <- coefci(m, vcov = vcovHC(m, type = "HC3"))
  tibble(model = model, term = rownames(ct), b = round(ct[, 1], 3), se_hc3 = round(ct[, 2], 3),
         ci.lower = round(ci[, 1], 3), ci.upper = round(ci[, 2], 3), t = round(ct[, 3], 2),
         p = fmt_p(ct[, 4]), N = nobs(m), r2 = round(summary(m)$r.squared, 3))
}

d_cohen <- with(ic_dat, (mean(fs_ic[sterilised == 1]) - mean(fs_ic[sterilised == 0])) / sd(fs_ic))

tidy_glm <- function(m, model, robust = FALSE) {
  V  <- if (robust) vcovHC(m, type = "HC0") else vcov(m)
  ct <- coeftest(m, vcov = V)
  tibble(model = model, term = rownames(ct), ratio = round(exp(ct[, 1]), 3),
         ci.lower = round(exp(ct[, 1] - qnorm(.975) * ct[, 2]), 3),
         ci.upper = round(exp(ct[, 1] + qnorm(.975) * ct[, 2]), 3),
         z = round(ct[, 3], 2), p = fmt_p(ct[, 4]), N = nobs(m))
}

h4_dat  <- ster %>% filter(!is.na(no_info_perm), !is.na(indigenous), !is.na(rural))
m_h4_e  <- glm(no_info_perm ~ indigenous, data = h4_dat, family = binomial)
m_h4_r  <- glm(no_info_perm ~ rural, data = h4_dat, family = binomial)
m_h4_er <- glm(no_info_perm ~ indigenous + rural, data = h4_dat, family = binomial)
m_h4_95 <- glm(no_info_perm ~ indigenous + rural, data = filter(h4_dat, post1995 %in% TRUE), family = binomial)

cci_dat <- ster %>% filter(!is.na(CCI_base), !is.na(indigenous), !is.na(rural))
m_cci   <- glm(CCI_base ~ indigenous + rural, data = cci_dat, family = poisson)
m_cci_x <- glm(CCI_ext ~ indigenous + rural, data = filter(ster, !is.na(CCI_ext), !is.na(indigenous), !is.na(rural)), family = poisson)
disp <- sum(residuals(m_cci, type = "pearson")^2) / df.residual(m_cci)

phi_channels <- with(ster, cor(cci_arrep, cci_exprop, use = "complete.obs"))

library(survey)
options(survey.lonely.psu = "adjust")

wq <- function(x, w, p) { o <- order(x); x <- x[o]; cw <- cumsum(w[o]) / sum(w); x[which(cw >= p)[1]] }
q1_cut_w <- wq(ic_dat$fs_ic, ic_dat$w, 0.25)
ic_dat <- ic_dat %>% mutate(q1_w = as.integer(fs_ic <= q1_cut_w), q1s_w = as.integer(fs_ic < q1_cut_w))
des <- svydesign(ids = ~V021, strata = ~V022, weights = ~w, nest = TRUE,
  data = endes %>%
    left_join(ic_dat %>% select(CASEID, fs_ic, q1_w, q1s_w, method), by = "CASEID") %>%
    left_join(ic3_dat %>% select(CASEID, fs_ic3 = fs_ic, method3 = method), by = "CASEID") %>%
    left_join(ster %>% select(CASEID, no_info_perm, post1995, asked_325, cci_arrep, cci_exprop, exprop_pareja,
                              exprop_proveedor, exprop_programa, cci_sinalt, cci_incentivo, cci_condicional,
                              CCI_base, CCI_ext), by = "CASEID"))
d_ic  <- subset(des, !is.na(fs_ic))
d_ic3 <- subset(des, !is.na(fs_ic3))
d_st  <- subset(d_ic, method == "Sterilisation"); d_rv <- subset(d_ic, method == "Reversible")
d_ster <- subset(des, V312 == 6 & !is.na(indigenous))
d_h4  <- subset(des, V312 == 6 & !is.na(no_info_perm) & !is.na(indigenous) & !is.na(rural))
d_cci <- subset(des, V312 == 6 & !is.na(CCI_base) & !is.na(indigenous) & !is.na(rural))
d_ccx <- subset(des, V312 == 6 & !is.na(CCI_ext) & !is.na(indigenous) & !is.na(rural))

wmean <- function(f, d) unname(coef(svymean(f, d, na.rm = TRUE))[1])

h3_prop <- function(var, d) { ci <- svyciprop(as.formula(paste0("~", var)), d, method = "logit")
  est <- unname(coef(ci)); se <- unname(SE(ci)); lo <- unname(attr(ci, "ci")[1])
  list(est = est, se = se, lo = lo, p25 = pnorm((0.25 - est) / se)) }
st_s <- h3_prop("q1s_w", d_st); st_q <- h3_prop("q1_w", d_st)
rv_s <- h3_prop("q1s_w", d_rv); rv_q <- h3_prop("q1_w", d_rv)
all_s <- h3_prop("q1s_w", d_ic); all_q <- h3_prop("q1_w", d_ic)
diff_q <- svyglm(q1_w ~ method, design = d_ic, family = quasibinomial())
chi_q  <- svychisq(~ q1_w + method, d_ic)
d_cohen_w <- (wmean(~fs_ic, d_st) - wmean(~fs_ic, d_rv)) / sqrt(unname(coef(svyvar(~fs_ic, d_ic))))

mw_h3a <- svyglm(fs_ic ~ method, design = d_ic)
mw_h3b <- svyglm(fs_ic ~ method + indigenous + rural + V012 + educ, design = d_ic)
mw_h3e <- svyglm(fs_ic ~ method + indigenous, design = d_ic)
mw_h3c <- svyglm(fs_ic3 ~ method3, design = d_ic3)
mw_h3d <- svyglm(fs_ic3 ~ method3 + indigenous + rural + V012 + educ, design = d_ic3)

mw_h4_e  <- svyglm(no_info_perm ~ indigenous, design = d_h4, family = quasibinomial())
mw_h4_r  <- svyglm(no_info_perm ~ rural, design = d_h4, family = quasibinomial())
mw_h4_er <- svyglm(no_info_perm ~ indigenous + rural, design = d_h4, family = quasibinomial())
mw_h4_95 <- svyglm(no_info_perm ~ indigenous + rural, design = subset(d_h4, post1995 %in% TRUE), family = quasibinomial())
mw_cci   <- svyglm(CCI_base ~ indigenous + rural, design = d_cci, family = quasipoisson())
mw_cci_x <- svyglm(CCI_ext ~ indigenous + rural, design = d_ccx, family = quasipoisson())

mw_exp   <- svyglm(cci_exprop ~ indigenous + rural, design = d_cci, family = quasipoisson())

tidy_svy <- function(m, model, expo = FALSE) {
  ct <- summary(m)$coefficients; ci <- confint(m, df = degf(m$survey.design))
  tr_ <- if (expo) exp else identity
  tibble(model = model, term = rownames(ct), est = round(tr_(ct[, 1]), 3), se = round(ct[, 2], 3),
         ci.lower = round(tr_(ci[, 1]), 3), ci.upper = round(tr_(ci[, 2]), 3),
         t = round(ct[, 3], 2), p = fmt_p(ct[, 4]), N = nrow(m$survey.design))
}

wpct_by <- function(vars, d = d_ster) map_dfc(vars, function(v) {
  r <- svyby(as.formula(paste0("~", v)), ~indigenous, d, svymean, na.rm = TRUE)
  tibble(!!v := round(100 * r[[v]][order(r$indigenous)], 1)) })

elig <- endes %>% filter(mii_elig) %>%
  mutate(lost = if_any(all_of(ic_items), is.na), sterilised = V312 == 6,
         period = case_when(V316 < 1995 ~ "Before 1995", V316 >= 1995 ~ "1995 or later", TRUE ~ "No date"))
tab_loss <- elig %>% group_by(sterilised) %>%
  summarise(n = n(), n_lost = sum(lost), pct_lost = round(100 * mean(lost), 1), .groups = "drop")
tab_miss_item <- elig %>% group_by(sterilised) %>%
  summarise(n = n(), across(all_of(ic_items), ~ round(100 * mean(is.na(.)), 1)), .groups = "drop")
tab_1995 <- elig %>% group_by(sterilised, period) %>%
  summarise(n = n(), pct_lost = round(100 * mean(lost), 1), .groups = "drop")
loss_eth <- function(d, label) {
  d <- filter(d, !is.na(indigenous)); tt <- table(d$indigenous, d$lost); ch <- chisq.test(tt)
  d %>% group_by(indigenous) %>% summarise(n = n(), pct_lost = round(100 * mean(lost), 1), .groups = "drop") %>%
    mutate(subsample = label, chisq = round(unname(ch$statistic), 2), df = unname(ch$parameter), p = fmt_p(ch$p.value), .before = 1)
}
tab_loss_eth <- bind_rows(loss_eth(filter(elig, sterilised), "Sterilised, all"),
                          loss_eth(filter(elig, sterilised, period == "1995 or later"), "Sterilised, 1995 or later"),
                          loss_eth(filter(elig, period == "1995 or later"), "All eligible, 1995 or later"))

eth_lab <- function(x) if_else(x == 1, "Indigenous language", "Spanish")

T <- list()

T$T1_loadings <- bind_rows(cargas(fit_ic, "Informed Choice"), cargas(fit_da, "Decisional Authority"),
                           cargas(fit_ic3, "Informed Choice (3 factual items; robustness)"),
                           cargas(fit_icfj, "Informed Choice (3 factual items + S325FJ; robustness)"),
                           cargas(fit_ic_s, "Informed Choice (4 items, V3A04 skip recoded; sensitivity)")) %>%
  mutate(item = recode(item, ic2 = "V3A02 side effects", ic4 = "V3A04 managing side effects",
                       ic4_struct = "V3A04 managing side effects (recoded)", ic5 = "V3A05 other methods",
                       ic7 = "S325FB quality of explanation", icfj = "S325FJ doctor's explanation", da_health = "V743A own health care",
                       da_bigpurch = "V743B large purchases", da_dailypurch = "V743C daily purchases",
                       da_visits = "V743D family visits", da_food = "V743E daily food"))

T$T2_fit <- bind_rows(
  fit_row(fit_ic,     model = "Informed Choice"),
  fit_row(fit_ic3,    model = "Informed Choice (3 factual items; just-identified, df = 0)"),
  fit_row(fit_icfj,   model = "Informed Choice (3 factual items + S325FJ; robustness)"),
  fit_row(fit_ic_s,   model = "Informed Choice (4 items, V3A04 skip recoded; sensitivity)"),
  fit_row(fit_da,     model = "Decisional Authority (code 3 = intermediate)"),
  fit_row(fit_da_alt, model = "Decisional Authority (code 3 = lowest; sensitivity)"))

lam <- standardizedSolution(fit_ic) %>% filter(op == "=~") %>% pull(est.std)
T$T3_H1_summary <- tibble(
  dimension = c("Informed Choice", "Full Choice", "Full Choice (proxy: Decisional Authority)", "Free Choice"),
  specification = c("Reflective, 4 items", "Not estimable", "Reflective, 5 items", "Formative index (CCI)"),
  items_available = c("V3A02, V3A04, V3A05, S325FB", "S325A only (1 item); S325D=2 one category; no item on removal barriers",
                      "V743A-E (household decisions)", "S314, S325C (+ S325D=2/4/5)"),
  N = c(nrow(ic_dat), NA, nrow(da_dat), nrow(cci_dat)),
  cfi = c(fitMeasures(fit_ic, "cfi.scaled"), NA, fitMeasures(fit_da, "cfi.scaled"), NA),
  tli = c(fitMeasures(fit_ic, "tli.scaled"), NA, fitMeasures(fit_da, "tli.scaled"), NA),
  rmsea = c(fitMeasures(fit_ic, "rmsea.scaled"), NA, fitMeasures(fit_da, "rmsea.scaled"), NA),
  srmr = c(fitMeasures(fit_ic, "srmr"), NA, fitMeasures(fit_da, "srmr"), NA),
  evidence = c(sprintf("Good fit on all scaled indices; loadings %.2f-%.2f", min(lam), max(lam)),
               "Cannot be represented with ENDES IV items",
               sprintf("CFI >= .95 only; TLI < .95, RMSEA > .06. Correlation with V632 (who decides on contraception) = %.3f", crit$est.std),
               sprintf("Channels nearly uncorrelated (phi regret-expropriation = %.3f): formative, not CFA", phi_channels))) %>%
  mutate(across(c(cfi, tli, rmsea, srmr), ~ round(., 4)))

T$T4_V632_criterion <- tibble(
  relation = "Decisional Authority -> V632 (respondent / joint / husband)",
  r_std = round(crit$est.std, 3), se = round(crit$se, 3), ci.lower = round(crit$ci.lower, 3),
  ci.upper = round(crit$ci.upper, 3), p = fmt_p(crit$pvalue), N = nrow(da_crit))

T$T5a_H2_invariance_ethnicity <- tab_inv %>% filter(grouping == "Ethnicity (V131)") %>% select(-grouping)
T$T5b_H2_invariance_residence <- tab_inv %>% filter(grouping == "Residence (V025)") %>% select(-grouping)

k_st_s <- sum(ic_dat$q1_strict & ic_dat$sterilised == 1); k_rv_s <- sum(ic_dat$q1_strict & ic_dat$sterilised == 0)
p_pop_s <- mean(ic_dat$q1_strict)
bt25_s <- binom.test(k_st_s, n_st, p = 0.25, alternative = "greater")

T$T6_H3_quartile <- tibble(
  group = c("Reversible methods", "Sterilisation", "All (population)"),
  n = c(n_rv, n_st, nrow(ic_dat)),
  pct_below_q1_strict = round(100 * c(rv_s$est, st_s$est, all_s$est), 1),
  pct_bottom_quartile = round(100 * c(rv_q$est, st_q$est, all_q$est), 1),
  mean_score = round(c(wmean(~fs_ic, d_rv), wmean(~fs_ic, d_st), wmean(~fs_ic, d_ic)), 3))

dq <- summary(diff_q)$coefficients["methodSterilisation", ]
T$T7_H3_tests <- tibble(
  test = c("Sterilised strictly below Q1 vs 25% (one-sided; conservative)",
           "Sterilised at or below Q1 vs 25% (one-sided)",
           "Sterilised vs reversible, at or below Q1 (Rao-Scott)",
           "Standardised mean difference (Cohen's d), sterilised - reversible"),
  reference = c("0.250", "0.250", "-", "-"),
  estimate = c(sprintf("%.3f", st_s$est), sprintf("%.3f", st_q$est),
               sprintf("%.3f vs %.3f (OR %.2f)", st_q$est, rv_q$est, exp(dq[1])), sprintf("%.3f", d_cohen_w)),
  ci95 = c(sprintf("[%.3f, 1]", st_s$lo), sprintf("[%.3f, 1]", st_q$lo), "-", "-"),
  statistic = c(sprintf("z = %.2f", (st_s$est - 0.25) / st_s$se), sprintf("z = %.2f", (st_q$est - 0.25) / st_q$se),
                sprintf("F = %.2f", unname(chi_q$statistic)), "-"),
  p = c(fmt_p(st_s$p25), fmt_p(st_q$p25), fmt_p(chi_q$p.value), "-"))

T$T8_H3_regression <- bind_rows(tidy_svy(mw_h3a, "Bivariate"), tidy_svy(mw_h3e, "Equation (9): method + language"),
                                tidy_svy(mw_h3b, "Adjusted"),
                                tidy_svy(mw_h3c, "Bivariate, 3-item model (robustness)"),
                                tidy_svy(mw_h3d, "Adjusted, 3-item model (robustness)")) %>%
  rename(b = est) %>%
  mutate(term = recode(term, `(Intercept)` = "Intercept", methodSterilisation = "Sterilisation (ref. reversible)",
                       method3Sterilisation = "Sterilisation (ref. reversible)",
                       indigenous = "Indigenous language", rural = "Rural", V012 = "Age (years)",
                       educ1 = "Primary (ref. none)", educ2 = "Secondary", educ3 = "Higher"))

w_by <- function(f, by, d) { r <- svyby(f, by, d, svymean, na.rm = TRUE); r }
t9e <- w_by(~no_info_perm, ~indigenous, d_h4); t9r <- w_by(~no_info_perm, ~rural, d_h4)
T$T9_H4_permanence_desc <- bind_rows(
  h4_dat %>% count(level = eth_lab(indigenous), name = "n") %>% mutate(grouping = "Ethnicity", .before = 1) %>%
    left_join(tibble(level = eth_lab(t9e$indigenous), pct_not_informed = round(100 * t9e$no_info_perm, 1)), by = "level"),
  h4_dat %>% count(level = if_else(rural == 1, "Rural", "Urban"), name = "n") %>% mutate(grouping = "Residence", .before = 1) %>%
    left_join(tibble(level = if_else(t9r$rural == 1, "Rural", "Urban"), pct_not_informed = round(100 * t9r$no_info_perm, 1)), by = "level"),
  tibble(grouping = "Total", level = "All sterilised", n = nrow(h4_dat), pct_not_informed = round(100 * wmean(~no_info_perm, d_h4), 1)))

T$T10_H4_logit <- bind_rows(tidy_svy(mw_h4_e, "Bivariate: ethnicity", TRUE), tidy_svy(mw_h4_r, "Bivariate: residence", TRUE),
                            tidy_svy(mw_h4_er, "Joint", TRUE), tidy_svy(mw_h4_95, "Joint, sterilised 1995-2000", TRUE)) %>%
  rename(OR = est) %>% select(-se) %>%
  mutate(term = recode(term, `(Intercept)` = "Intercept (odds)", indigenous = "Indigenous language", rural = "Rural"))

n_eth <- ster %>% filter(!is.na(indigenous)) %>% group_by(indigenous) %>%
  summarise(n_sterilised = n(), n_regret = sum(!is.na(cci_arrep)), n_exprop = sum(!is.na(cci_exprop)),
            n_CCI = sum(!is.na(CCI_base)), n_S325A = sum(asked_325), .groups = "drop") %>% arrange(indigenous)
w11 <- wpct_by(c("cci_arrep", "cci_exprop"))
cm  <- map_dfc(c("CCI_base", "CCI_ext"), function(v) { r <- svyby(as.formula(paste0("~", v)), ~indigenous, d_ster, svymean, na.rm = TRUE)
  tibble(!!v := round(r[[v]][order(r$indigenous)], 3)) })
T$T11_CCI_by_ethnicity <- tibble(group = eth_lab(n_eth$indigenous), n_sterilised = n_eth$n_sterilised,
  n_regret = n_eth$n_regret, pct_regret = w11$cci_arrep, n_exprop = n_eth$n_exprop, pct_exprop = w11$cci_exprop,
  n_CCI = n_eth$n_CCI, CCI_base_mean = cm$CCI_base, CCI_ext_mean = cm$CCI_ext)

w12 <- wpct_by(c("cci_arrep", "cci_exprop", "exprop_pareja", "exprop_proveedor", "exprop_programa",
                 "cci_sinalt", "cci_incentivo", "cci_condicional"))
T$T12_channels <- bind_cols(tibble(group = eth_lab(n_eth$indigenous), n_S325A = n_eth$n_S325A), w12) %>%
  rename(regret = cci_arrep, expropriation_any = cci_exprop, by_partner = exprop_pareja, by_provider = exprop_proveedor,
         by_programme_fieldworker = exprop_programa, no_other_method = cci_sinalt, material_incentive = cci_incentivo,
         benefit_conditionality = cci_condicional)

T$T13_CCI_poisson <- bind_rows(tidy_svy(mw_cci, "CCI base (2 channels)", TRUE),
                               tidy_svy(mw_cci_x, "CCI extended (5 channels)", TRUE),
                               tidy_svy(mw_exp, "Expropriation only (RR)", TRUE)) %>%
  rename(IRR = est) %>% select(-se) %>%
  mutate(term = recode(term, `(Intercept)` = "Intercept (mean)", indigenous = "Indigenous language", rural = "Rural"))

T$T14_loss <- tab_loss %>% mutate(sterilised = if_else(sterilised, "Sterilised", "Reversible methods"))
T$T15_missing_items <- tab_miss_item %>% mutate(sterilised = if_else(sterilised, "Sterilised", "Reversible methods")) %>%
  rename(any_of(c(V3A02 = "ic2", V3A04 = "ic4", V3A05 = "ic5", S325FB = "ic7")))
T$T16_loss_by_ethnicity <- tab_loss_eth %>% mutate(indigenous = eth_lab(indigenous)) %>% rename(group = indigenous)
T$T17_loss_by_period <- tab_1995 %>% mutate(sterilised = if_else(sterilised, "Sterilised", "Reversible methods"))
t18 <- svytable(~indigenous + S325A, subset(d_ster, !is.na(S325A)))
T$T18_full_choice <- ster %>% filter(!is.na(indigenous), !is.na(S325A)) %>%
  count(indigenous, S325A) %>%
  left_join(as.data.frame(prop.table(t18, 1)) %>% transmute(indigenous = as.integer(as.character(indigenous)),
            S325A = as.numeric(as.character(S325A)), pct_valid = round(100 * Freq, 1)), by = c("indigenous", "S325A")) %>%
  mutate(group = eth_lab(indigenous), .before = 1) %>% select(-indigenous) %>%
  mutate(S325A = recode(as.character(S325A), `1` = "Yes, the method she wanted", `2` = "No",
                        `3` = "No preference", `4` = "Did not want to use any method", `6` = "Other"))

T$T19_S325FB_credibility <- tab_s325fb

fit_ic_u <- cfa(ic_model, data = ic_dat, ordered = ic_items, estimator = "WLSMV", std.lv = TRUE)
inv_u <- function(grp, partial = "") {
  d <- ic_dat %>% filter(!is.na(.data[[grp]])) %>% mutate(g = factor(.data[[grp]]))
  c0 <- mk_inv(d, "", W = NULL); f1 <- mk_inv(d, c("thresholds", "loadings"), partial, W = NULL)
  t <- lavTestLRT(f1, c0, method = "satorra.2000")
  c(d_cfi = unname(fitMeasures(f1, "cfi.scaled") - fitMeasures(c0, "cfi.scaled")), p = t[2, "Pr(>Chisq)"])
}
ex <- function(m, term) { b <- coef(m)[term]; se <- sqrt(diag(vcov(m)))[term]; c(est = unname(exp(b)), lo = unname(exp(b - 1.96 * se)), hi = unname(exp(b + 1.96 * se))) }
fmt_ci <- function(v, d = 2) sprintf(paste0("%.", d, "f [%.", d, "f, %.", d, "f]"), v[1], v[2], v[3])
ie_u <- tab_inv %>% filter(grouping == "Ethnicity (V131)", panel == "A. Main model (4 items)")
ir_u <- tab_inv %>% filter(grouping == "Residence (V025)", panel == "A. Main model (4 items)")
inv_cell <- function(r) sprintf("dCFI = %.4f; p = %s", r$d_cfi, r$d_p)
ue <- inv_u("indigenous"); up <- inv_u("indigenous", "InformedChoice=~ic7"); ur <- inv_u("rural")
inv_cell_u <- function(v) sprintf("dCFI = %.4f; p = %s", v["d_cfi"], fmt_p(v["p"]))
exu <- function(m, term, robust = FALSE) { V <- if (robust) vcovHC(m, type = "HC0") else vcov(m)
  b <- coef(m)[term]; se <- sqrt(V[term, term]); c(exp(b), exp(b - 1.96 * se), exp(b + 1.96 * se)) }
b_w <- coef(mw_h3a)["methodSterilisation"]; se_w <- sqrt(vcov(mw_h3a)["methodSterilisation", "methodSterilisation"])
T$T21_weighted_sensitivity <- tibble(
  main_estimate = rep("Weighted", 11),
  result = c("Informed Choice: CFI / TLI / RMSEA (scaled)",
             "H2 ethnicity: full invariance", "H2 ethnicity: partial invariance (S325FB free)", "H2 residence: full invariance",
             "H3: % sterilised strictly below Q1", "H3: % sterilised at or below Q1", "H3: b sterilisation (score)",
             "H4: OR indigenous language (not told permanent)", "H4: OR rural (not told permanent)",
             "H4: IRR indigenous language (CCI)", "H4: IRR rural (CCI)"),
  unweighted = c(sprintf("%.3f / %.3f / %.3f", fitMeasures(fit_ic_u, "cfi.scaled"), fitMeasures(fit_ic_u, "tli.scaled"), fitMeasures(fit_ic_u, "rmsea.scaled")),
                 inv_cell_u(ue), inv_cell_u(up), inv_cell_u(ur),
                 sprintf("%.1f%%", 100 * k_st_s / n_st), sprintf("%.1f%%", 100 * k_st / n_st),
                 sprintf("%.3f (SE %.3f)", coef(m_h3a)[2], sqrt(vcovHC(m_h3a, type = "HC3")[2, 2])),
                 fmt_ci(exu(m_h4_er, "indigenous")), fmt_ci(exu(m_h4_er, "rural")),
                 fmt_ci(exu(m_cci, "indigenous", TRUE)), fmt_ci(exu(m_cci, "rural", TRUE))),
  weighted = c(sprintf("%.3f / %.3f / %.3f", fitMeasures(fit_ic, "cfi.scaled"), fitMeasures(fit_ic, "tli.scaled"), fitMeasures(fit_ic, "rmsea.scaled")),
               inv_cell(ie_u[2, ]), inv_cell(ie_u[3, ]), inv_cell(ir_u[2, ]),
               sprintf("%.1f%%", 100 * st_s$est), sprintf("%.1f%%", 100 * st_q$est),
               sprintf("%.3f (SE %.3f)", b_w, se_w),
               fmt_ci(ex(mw_h4_er, "indigenous")), fmt_ci(ex(mw_h4_er, "rural")),
               fmt_ci(ex(mw_cci, "indigenous")), fmt_ci(ex(mw_cci, "rural"))))

titles <- tribble(
  ~key, ~en, ~es,
  "T1_loadings", "Table 1. Standardised factor loadings (WLSMV) - weighted", "Tabla 1. Cargas factoriales estandarizadas (WLSMV) - ponderado",
  "T2_fit", "Table 2. Scaled fit indices - weighted", "Tabla 2. Indices de ajuste escalados - ponderado",
  "T3_H1_summary", "Table 3. H1 - Fragmentation of the construct", "Tabla 3. H1 - Fragmentacion del constructo",
  "T4_V632_criterion", "Table 4. Decisional Authority and the external criterion V632", "Tabla 4. Autoridad Decisional y el criterio externo V632",
  "T5a_H2_invariance_ethnicity", "Table 5a. H2 - Measurement invariance of Informed Choice by ethnicity (0 = Spanish, 1 = indigenous language) - weighted", "Tabla 5a. H2 - Invarianza de medicion de Informed Choice por etnia (0 = castellano, 1 = lengua indigena) - ponderado",
  "T5b_H2_invariance_residence", "Table 5b. H2 - Measurement invariance of Informed Choice by residence (0 = urban, 1 = rural) - weighted", "Tabla 5b. H2 - Invarianza de medicion de Informed Choice por residencia (0 = urbana, 1 = rural) - ponderado",
  "T6_H3_quartile", "Table 6. H3 - Share in the bottom quartile of Informed Choice, by method (weighted)", "Tabla 6. H3 - Proporcion en el cuartil inferior de Informed Choice, por metodo (ponderado)",
  "T7_H3_tests", "Table 7. H3 - Tests of the bottom-quartile concentration (weighted, design-based)", "Tabla 7. H3 - Contrastes de la concentracion en el cuartil inferior (ponderado, segun el diseno)",
  "T8_H3_regression", "Table 8. H3 - Linear regression of the Informed Choice score on method type (weighted; design-based SE)", "Tabla 8. H3 - Regresion lineal de la puntuacion de Informed Choice sobre el tipo de metodo (ponderada; EE segun el diseno)",
  "T9_H4_permanence_desc", "Table 9. H4 - Sterilised women not told they could not have more children (V3A01) (weighted %)", "Tabla 9. H4 - Esterilizadas a las que no se informo de que no podrian tener mas hijos (V3A01) (% ponderados)",
  "T10_H4_logit", "Table 10. H4 - Logistic regression of non-information about permanence (weighted, design-based CI)", "Tabla 10. H4 - Regresion logistica de la desinformacion sobre la permanencia (ponderada, IC segun el diseno)",
  "T11_CCI_by_ethnicity", "Table 11. Restricted choice index (CCI) by ethnicity, sterilised women (weighted)", "Tabla 11. Indice de eleccion restringida (CCI) por etnia, esterilizadas (ponderado)",
  "T12_channels", "Table 12. Prevalence of each restriction channel (%), sterilised women (weighted)", "Tabla 12. Prevalencia de cada canal de restriccion (%), esterilizadas (ponderado)",
  "T13_CCI_poisson", "Table 13. H4 - Poisson regression of the CCI (weighted; design-based CI)", "Tabla 13. H4 - Regresion de Poisson sobre el CCI (ponderada; IC segun el diseno)",
  "T14_loss", "Table 14. Case loss in the Informed Choice model, eligible subsample", "Tabla 14. Perdida de casos en el modelo de Informed Choice, submuestra elegible",
  "T15_missing_items", "Table 15. Missingness by item (%)", "Tabla 15. Ausencia por item (%)",
  "T16_loss_by_ethnicity", "Table 16. Differential case loss by ethnicity", "Tabla 16. Perdida diferencial por etnia",
  "T17_loss_by_period", "Table 17. Case loss by year the method was started (question 321)", "Tabla 17. Perdida segun ano de inicio del metodo (preg. 321)",
  "T21_weighted_sensitivity", "Table 21. Sensitivity: weighted (reported) vs unweighted estimates", "Tabla 21. Sensibilidad: estimaciones ponderadas (las que se informan) frente a sin ponderar",
  "T19_S325FB_credibility", "Table 19. S325FB: rating of the explanation by number of factual items answered 'yes' (4-item sample) - weighted %", "Tabla 19. S325FB: valoracion de la explicacion segun el numero de items factuales respondidos 'si' (muestra de 4 items) - % ponderados",
  "T18_full_choice", "Table 18. S325A: is she using the method she wanted? (sterilised, weighted valid %)", "Tabla 18. S325A: usa el metodo que queria? (esterilizadas, % validos ponderados)")

col_es <- c(
  dimension = "Dimension", item = "Item", lambda = "Carga (\u03bb)", se = "EE", z = "z", p = "p",
  ci.lower = "IC95% inf.", ci.upper = "IC95% sup.", N = "N", model = "Modelo",
  chisq.scaled = "\u03c7\u00b2 escalado", df.scaled = "gl", pvalue.scaled = "p (\u03c7\u00b2)", cfi.scaled = "CFI", tli.scaled = "TLI",
  rmsea.scaled = "RMSEA", rmsea.ci.lower.scaled = "RMSEA IC inf.", rmsea.ci.upper.scaled = "RMSEA IC sup.", srmr = "SRMR",
  specification = "Especificacion", items_available = "Items disponibles", cfi = "CFI", tli = "TLI", rmsea = "RMSEA",
  evidence = "Evidencia", relation = "Relacion", r_std = "r estandarizada",
  grouping = "Agrupamiento", panel = "Panel", n_g0 = "n grupo 0", n_g1 = "n grupo 1", chisq = "\u03c7\u00b2", df = "gl",
  d_cfi = "\u0394CFI", d_rmsea = "\u0394RMSEA", d_chisq = "\u0394\u03c7\u00b2", d_df = "\u0394gl", d_p = "p (\u0394\u03c7\u00b2)", verdict = "Dictamen",
  group = "Grupo", n = "n", n_bottom_quartile = "n cuartil inferior", pct_bottom_quartile = "% cuartil inferior",
  mean_score = "Puntuacion media", test = "Contraste", reference = "Referencia", estimate = "Estimacion",
  ci95 = "IC 95 %", statistic = "Estadistico", term = "Termino", b = "b", se_hc3 = "EE (HC3)", t = "t", r2 = "R\u00b2",
  level = "Categoria", not_informed = "No informadas", pct_not_informed = "% no informadas", OR = "OR", IRR = "IRR",
  n_sterilised = "n esterilizadas", n_regret = "n (arrep.)", pct_regret = "% arrepentimiento",
  n_exprop = "n (exprop.)", pct_exprop = "% expropiacion", n_CCI = "n (CCI)", CCI_base_mean = "CCI base (media)",
  CCI_ext_mean = "CCI ampliado (media)", n_S325A = "n (S325A valido)", regret = "Arrepentimiento",
  expropriation_any = "Expropiacion (cualquiera)", by_partner = "Por la pareja", by_provider = "Por el proveedor",
  by_programme_fieldworker = "Por personal de campo", no_other_method = "Sin otro metodo",
  material_incentive = "Incentivo material", benefit_conditionality = "Condicionalidad de beneficios",
  sterilised = "Grupo", n_lost = "Perdidos", pct_lost = "% perdidos", subsample = "Submuestra",
  period = "Inicio del metodo", S325A = "S325A", pct_valid = "% validos", result = "Resultado", main_estimate = "Version informada", unweighted = "Sin ponderar (sensibilidad)", weighted = "Ponderado (informado)", pct_below_q1_strict = "% estrictamente < Q1", n_informed = "Items factuales = si (0-3)",
  pct_good = "% buena",
  pct_regular = "% regular", pct_bad = "% mala",
  V3A02 = "V3A02", V3A04 = "V3A04", V3A05 = "V3A05", S325FB = "S325FB")

val_es <- c(
  "Informed Choice" = "Informed Choice", "Decisional Authority" = "Autoridad Decisional",
  "Informed Choice (3 factual items)" = "Informed Choice (3 items factuales)",
  "Informed Choice (3 factual items + S325FJ; robustness)" = "Informed Choice (3 items factuales + S325FJ; robustez)",
  "A2. Robustness (3 factual items + S325FJ)" = "A2. Robustez (3 items factuales + S325FJ)",
  "S325FJ doctor's explanation" = "S325FJ explicacion del medico",
  "Full invariance" = "Invarianza completa", "none" = "ninguno", "loadings" = "cargas",
  "loadings + intercepts" = "cargas + interceptos", "loadings + thresholds" = "cargas + umbrales",
  "Informed Choice (4 items incl. S325FB; robustness)" = "Informed Choice (4 items con S325FB; robustez)",
  "Informed Choice (4 items, V3A04 skip recoded; sensitivity)" = "Informed Choice (4 items, salto de V3A04 recodificado; sensibilidad)",
  "Informed Choice (3 factual items; just-identified, df = 0)" = "Informed Choice (3 items factuales; exactamente identificado, gl = 0)",
  "Reflective, 3 items" = "Reflexiva, 3 items", "V3A02, V3A04, V3A05 (S325FB excluded)" = "V3A02, V3A04, V3A05 (S325FB excluido)",
  "A. Main model (4 items)" = "A. Modelo principal (4 items)",
  "B. Robustness (3 factual items)" = "B. Robustez (3 items factuales)",
  "C. Robustness (3 factual items + S325FJ)" = "C. Robustez (3 items factuales + S325FJ)",
  "Informed Choice (3 factual items; robustness)" = "Informed Choice (3 items factuales; robustez)",
  "Informed Choice: CFI / TLI / RMSEA (scaled)" = "Informed Choice: CFI / TLI / RMSEA (escalados)",
  "H2 ethnicity: full invariance" = "H2 etnia: invarianza completa",
  "H2 ethnicity: partial invariance (S325FB free)" = "H2 etnia: invarianza parcial (S325FB libre)",
  "H2 residence: full invariance" = "H2 residencia: invarianza completa",
  "H3: % sterilised strictly below Q1" = "H3: % esterilizadas estrictamente < Q1",
  "H3: % sterilised at or below Q1" = "H3: % esterilizadas en Q1 o por debajo",
  "H3: b sterilisation (score)" = "H3: b esterilizacion (puntuacion)",
  "H4: OR indigenous language (not told permanent)" = "H4: OR lengua indigena (no informada de la permanencia)",
  "H4: OR rural (not told permanent)" = "H4: OR rural (no informada de la permanencia)",
  "Sterilised strictly below Q1 vs 25% (one-sided; conservative)" = "Esterilizadas estrictamente por debajo de Q1 frente al 25 % (unilateral; conservador)",
  "Sterilised at or below Q1 vs 25% (one-sided)" = "Esterilizadas en Q1 o por debajo frente al 25 % (unilateral)",
  "Sterilised vs reversible, at or below Q1 (Rao-Scott)" = "Esterilizadas frente a reversibles, en Q1 o por debajo (Rao-Scott)",
  "Weighted" = "Ponderado", "Unweighted" = "Sin ponderar",
  "H4: IRR indigenous language (CCI)" = "H4: IRR lengua indigena (CCI)", "H4: IRR rural (CCI)" = "H4: IRR rural (CCI)",
  "Equation (9): method + language" = "Ecuacion (9): metodo + lengua",
  "Expropriation only (RR)" = "Solo expropiacion (RR)",
  "Bivariate, 3-item model (robustness)" = "Bivariado, modelo de 3 items (robustez)",
  "Adjusted, 3-item model (robustness)" = "Ajustado, modelo de 3 items (robustez)",
  "Binomial: sterilised strictly below Q1 vs 25% (one-sided; conservative)" = "Binomial: esterilizadas estrictamente por debajo de Q1 frente al 25 % (unilateral; conservador)",
  "Good fit on all scaled indices; loadings 0.51-0.57" = "Buen ajuste en todos los indices escalados; cargas 0,51-0,57",
  "B. Robustness (4 items incl. S325FB)" = "B. Robustez (4 items con S325FB)",
  "C. Draft sequence (4 items)" = "C. Secuencia del borrador (4 items)",
  "Full invariance (thresholds + loadings)" = "Invarianza completa (umbrales + cargas)",
  "Partial invariance (S325FB loading free)" = "Invarianza parcial (carga de S325FB libre)",
  "Bivariate, 4-item model (robustness)" = "Bivariado, modelo de 4 items (robustez)",
  "Adjusted, 4-item model (robustness)" = "Ajustado, modelo de 4 items (robustez)",
  "Decisional Authority (code 3 = intermediate)" = "Autoridad Decisional (codigo 3 = nivel intermedio)",
  "Decisional Authority (code 3 = lowest; sensitivity)" = "Autoridad Decisional (codigo 3 = nivel inferior; sensibilidad)",
  "V3A02 side effects" = "V3A02 efectos secundarios", "V3A04 managing side effects" = "V3A04 manejo de efectos",
  "V3A04 managing side effects (recoded)" = "V3A04 manejo de efectos (recodificado)",
  "V3A05 other methods" = "V3A05 otros metodos", "S325FB quality of explanation" = "S325FB calidad de la explicacion",
  "V743A own health care" = "V743A atencion de salud propia", "V743B large purchases" = "V743B compras grandes",
  "V743C daily purchases" = "V743C compras diarias", "V743D family visits" = "V743D visitas familiares",
  "V743E daily food" = "V743E comida diaria",
  "Full Choice" = "Full Choice", "Full Choice (proxy: Decisional Authority)" = "Full Choice (sustituto: Autoridad Decisional)",
  "Free Choice" = "Free Choice", "Reflective, 4 items" = "Reflexiva, 4 items", "Not estimable" = "No estimable",
  "Reflective, 5 items" = "Reflexiva, 5 items", "Formative index (CCI)" = "Indice formativo (CCI)",
  "S325A only (1 item); S325D=2 one category; no item on removal barriers" = "Solo S325A (1 item); S325D=2 una categoria; ningun item sobre barreras a la retirada",
  "V743A-E (household decisions)" = "V743A-E (decisiones del hogar)",
  "Good fit on all indices; moderate loadings (0.51-0.57)" = "Buen ajuste en todos los indices; cargas moderadas (0,51-0,57)",
  "Cannot be represented with ENDES IV items" = "No puede representarse con los items de la ENDES IV",
  "Decisional Authority -> V632 (respondent / joint / husband)" = "Autoridad Decisional -> V632 (entrevistada / conjunta / esposo)",
  "Ethnicity (V131)" = "Etnia (V131)", "Residence (V025)" = "Residencia (V025)",
  "Configural" = "Configural", "Metric" = "Metrica", "Scalar (thresholds)" = "Escalar (umbrales)",
  "Thresholds (equivalent to configural)" = "Umbrales (equivalente al configural)",
  "Thresholds + loadings (full invariance)" = "Umbrales + cargas (invarianza completa)",
  "A. Wu & Estabrook (2016)" = "A. Wu y Estabrook (2016)", "B. Draft sequence" = "B. Secuencia del borrador",
  "C. Partial invariance" = "C. Invarianza parcial",
  "Full, loading of V3A02 free" = "Completa, carga de V3A02 libre", "Full, loading of V3A04 free" = "Completa, carga de V3A04 libre",
  "Full, loading of V3A05 free" = "Completa, carga de V3A05 libre", "Full, loading of S325FB free" = "Completa, carga de S325FB libre",
  "no test (same df as reference model)" = "sin contraste (mismos gl que el modelo de referencia)",
  "baseline" = "linea de base", "holds (dCFI >= -0.01)" = "se sostiene (\u0394CFI \u2265 -0,01)",
  "not supported (dCFI < -0.01)" = "no se sostiene (\u0394CFI < -0,01)",
  "Reversible methods" = "Metodos reversibles", "Sterilisation" = "Esterilizacion", "All (population)" = "Total (poblacion)",
  "Binomial: sterilised in bottom quartile vs 25% (one-sided)" = "Binomial: esterilizadas en el cuartil inferior frente al 25 % (unilateral)",
  "Binomial: sterilised in bottom quartile vs population share (one-sided)" = "Binomial: esterilizadas en el cuartil inferior frente a la proporcion poblacional (unilateral)",
  "Two-sample proportions: sterilised vs reversible" = "Diferencia de proporciones: esterilizadas frente a reversibles",
  "Standardised mean difference (Cohen's d), sterilised - reversible" = "Diferencia de medias estandarizada (d de Cohen), esterilizadas - reversibles",
  "Bivariate" = "Bivariado", "Adjusted" = "Ajustado", "Intercept" = "Intercepto",
  "Sterilisation (ref. reversible)" = "Esterilizacion (ref. reversible)", "Indigenous language" = "Lengua indigena",
  "Rural" = "Rural", "Urban" = "Urbana", "Age (years)" = "Edad (anos)", "Primary (ref. none)" = "Primaria (ref. sin educacion)",
  "Secondary" = "Secundaria", "Higher" = "Superior", "Ethnicity" = "Etnia", "Residence" = "Residencia", "Total" = "Total",
  "Spanish" = "Castellano", "All sterilised" = "Todas las esterilizadas",
  "Bivariate: ethnicity" = "Bivariado: etnia", "Bivariate: residence" = "Bivariado: residencia", "Joint" = "Conjunto",
  "Joint, sterilised 1995-2000" = "Conjunto, esterilizadas 1995-2000", "Intercept (odds)" = "Intercepto (odds)",
  "Intercept (mean)" = "Intercepto (media)", "CCI base (2 channels)" = "CCI base (2 canales)",
  "CCI extended (5 channels)" = "CCI ampliado (5 canales)", "Sterilised" = "Esterilizadas",
  "Sterilised, all" = "Esterilizadas, todas", "Sterilised, 1995 or later" = "Esterilizadas, 1995 o despues",
  "All eligible, 1995 or later" = "Todas las elegibles, 1995 o despues",
  "Before 1995" = "Antes de 1995", "1995 or later" = "1995 o despues", "No date" = "Sin fecha",
  "Yes, the method she wanted" = "Si, el metodo que queria", "No" = "No", "No preference" = "Sin preferencia",
  "Did not want to use any method" = "No queria usar ningun metodo", "Other" = "Otro")

translate_tab <- function(df) {
  df <- df %>% mutate(across(where(is.character), function(x) {
    out <- ifelse(x %in% names(val_es), unname(val_es[x]), x)
    out <- gsub("CFI >= .95 only; TLI < .95, RMSEA > .06. Correlation with V632 (who decides on contraception) = ",
                "Solo CFI \u2265 0,95; TLI < 0,95 y RMSEA > 0,06. Correlacion con V632 (quien decide sobre la anticoncepcion) = ", out, fixed = TRUE)
    out <- gsub("Just-identified (df = 0); loadings ", "Exactamente identificado (gl = 0); cargas ", out, fixed = TRUE)
    out <- gsub(". Multigroup invariant model fits: ethnicity", ". Ajuste del modelo multigrupo invariante: etnia", out, fixed = TRUE)
    out <- gsub("; residence CFI", "; residencia CFI", out, fixed = TRUE)
    out <- gsub("Channels nearly uncorrelated (phi regret-expropriation = ",
                "Canales practicamente incorrelados (phi arrepentimiento-expropiacion = ", out, fixed = TRUE)
    out <- gsub("): formative, not CFA", "): formativo, no AFC", out, fixed = TRUE)
    out <- gsub("X2 = ", "\u03c7\u00b2 = ", out, fixed = TRUE)
    out <- gsub(" vs ", " frente a ", out, fixed = TRUE)
    out <- ifelse(grepl("^\\[", out), gsub(", ", "; ", out, fixed = TRUE), out)
    out <- gsub("<.001", "<0,001", out, fixed = TRUE)
    out <- gsub("(?<=\\d)\\.(?=\\d)", ",", out, perl = TRUE)
    out
  }))
  names(df) <- ifelse(names(df) %in% names(col_es), col_es[names(df)], names(df))
  df
}
T_es <- map(T, translate_tab)

col_en <- c(
  dimension = "Dimension", item = "Item", lambda = "Loading (\u03bb)", se = "SE", ci.lower = "95% CI lower",
  ci.upper = "95% CI upper", model = "Model", chisq.scaled = "Scaled \u03c7\u00b2", df.scaled = "df",
  pvalue.scaled = "p (\u03c7\u00b2)", cfi.scaled = "CFI", tli.scaled = "TLI", rmsea.scaled = "RMSEA",
  rmsea.ci.lower.scaled = "RMSEA CI lower", rmsea.ci.upper.scaled = "RMSEA CI upper", srmr = "SRMR",
  specification = "Specification", items_available = "Items available", cfi = "CFI", tli = "TLI", rmsea = "RMSEA",
  evidence = "Evidence", relation = "Relation", r_std = "Standardised r", panel = "Panel",
  n_g0 = "n group 0", n_g1 = "n group 1", chisq = "\u03c7\u00b2", d_cfi = "\u0394CFI", d_rmsea = "\u0394RMSEA",
  d_chisq = "\u0394\u03c7\u00b2", d_df = "\u0394df", d_p = "p (\u0394\u03c7\u00b2)", verdict = "Verdict",
  group = "Group", n_bottom_quartile = "n bottom quartile", pct_bottom_quartile = "% bottom quartile",
  mean_score = "Mean score", test = "Test", reference = "Reference", estimate = "Estimate", ci95 = "95% CI",
  statistic = "Statistic", term = "Term", se_hc3 = "SE (HC3)", r2 = "R\u00b2", grouping = "Grouping", level = "Category",
  not_informed = "Not informed", pct_not_informed = "% not informed", n_sterilised = "n sterilised",
  n_regret = "n (regret)", pct_regret = "% regret", n_exprop = "n (expropriation)", pct_exprop = "% expropriation",
  n_CCI = "n (CCI)", CCI_base_mean = "CCI base (mean)", CCI_ext_mean = "CCI extended (mean)",
  n_S325A = "n (valid S325A)", regret = "Regret", expropriation_any = "Expropriation (any)", by_partner = "By partner",
  by_provider = "By provider", by_programme_fieldworker = "By programme fieldworker", no_other_method = "No other method",
  material_incentive = "Material incentive", benefit_conditionality = "Benefit conditionality",
  sterilised = "Group", n_lost = "Lost", pct_lost = "% lost", subsample = "Subsample", period = "Method started",
  pct_valid = "% valid", result = "Result", main_estimate = "Reported version", unweighted = "Unweighted (sensitivity)", weighted = "Weighted (reported)", pct_below_q1_strict = "% strictly < Q1", n_informed = "Factual items = yes (0-3)",
  pct_good = "% good",
  pct_regular = "% regular", pct_bad = "% bad")
T_en <- map(T, function(df) { names(df) <- ifelse(names(df) %in% names(col_en), col_en[names(df)], names(df)); df })

iwalk(T, ~ write.csv(.x, file.path(OUT, "csv", paste0(.y, ".csv")), row.names = FALSE, na = ""))

write_book <- function(tabs, lang, file) {
  wb <- createWorkbook()
  for (k in names(tabs)) {
    sh <- substr(k, 1, 31); addWorksheet(wb, sh)
    writeData(wb, sh, titles[[lang]][titles$key == k], startRow = 1)
    writeData(wb, sh, tabs[[k]], startRow = 3, keepNA = FALSE)
  }
  saveWorkbook(wb, file, overwrite = TRUE)
}
write_book(T_en, "en", file.path(OUT, "tablas_EN.xlsx"))
write_book(T_es, "es", file.path(OUT, "tablas_ES.xlsx"))

notes <- list(
  en = c("Source: ENDES IV (INEI, Peru, 2000), own calculations. All estimates are weighted with the DHS sample weight (V005). Measurement models: WLSMV with sampling weights (lavaan). Proportions and regressions: complex sample design (clusters V021, strata V022; subsamples as domains). n are unweighted counts; Tables 14-17 (case loss) describe the sample and are unweighted. Table 21 compares weighted and unweighted results.",
         "Estimator: WLSMV (lavaan 0.6-21), latent variance fixed to 1. Scaled (mean- and variance-adjusted) fit indices.",
         "Invariance identified following Wu & Estabrook (2016) via semTools::measEq.syntax; \u0394\u03c7\u00b2 is the scaled difference test (Satorra, 2000). Panel B reproduces the draft's sequence for comparison only: its scalar model has the same df as the metric model, so that step is not a nested test.",
         "Ethnicity: language spoken (V131), 1 = Quechua, Aymara or other native language. Residence: V025."),
  es = c("Fuente: ENDES IV (INEI, Peru, 2000), elaboracion propia. Todas las estimaciones estan ponderadas con el peso muestral DHS (V005). Modelos de medida: WLSMV con pesos muestrales (lavaan). Proporciones y regresiones: diseno muestral complejo (conglomerados V021, estratos V022; submuestras como dominios). Las n son recuentos sin ponderar; las Tablas 14-17 (perdida de casos) describen la muestra y no se ponderan. La Tabla 21 compara resultados ponderados y sin ponderar.",
         "Estimador: WLSMV (lavaan 0.6-21), varianza latente fijada en 1. Indices de ajuste escalados (ajuste de media y varianza).",
         "Invarianza identificada segun Wu y Estabrook (2016) mediante semTools::measEq.syntax; \u0394\u03c7\u00b2 es la prueba de diferencia escalada (Satorra, 2000). El panel B reproduce la secuencia del borrador solo a efectos comparativos: su modelo escalar tiene los mismos gl que el metrico, por lo que ese paso no es un contraste anidado.",
         "Etnia: lengua (V131), 1 = quechua, aymara u otra lengua nativa. Residencia: V025."))

write_doc <- function(tabs, lang, file) {
  dm <- if (lang == "es") "," else "."
  set_flextable_defaults(font.family = "Times New Roman", font.size = 8, padding = 2, na_str = "")
  doc <- read_docx() %>%
    body_add_par(if (lang == "es") "Resultados - ENDES IV (2000)" else "Results - ENDES IV (2000)", style = "heading 1")
  for (n in notes[[lang]]) doc <- body_add_par(doc, n, style = "Normal")
  sect_land <- prop_section(page_size = page_size(orient = "landscape"), type = "nextPage")
  for (k in names(tabs)) {

    tb <- tabs[[k]] %>% mutate(across(where(is.numeric), function(x) {
      v <- vapply(x, function(e) if (is.na(e)) "" else format(e, scientific = FALSE, digits = 10, drop0trailing = TRUE), "")
      if (dm == ",") v <- gsub(".", ",", v, fixed = TRUE)
      v
    }))
    ft <- flextable(tb) %>% align(j = which(vapply(tabs[[k]], is.numeric, TRUE)), align = "right", part = "all") %>% bold(part = "header") %>% autofit() %>% fit_to_width(9.5)
    doc <- doc %>% body_add_par(titles[[lang]][titles$key == k], style = "heading 2") %>% body_add_flextable(ft)
  }
  doc <- body_end_block_section(doc, block_section(sect_land))
  print(doc, target = file)
  init_flextable_defaults()
}
write_doc(T_en, "en", file.path(OUT, "Resultados_EN.docx"))
write_doc(T_es, "es", file.path(OUT, "Resultados_ES.docx"))

COL <- c(blue = "#2a78d6", orange = "#eb6834")
INK <- "#0b0b0b"; INK2 <- "#52514e"; MUTED <- "#898781"; GRID <- "#e1e0d9"
theme_tfm <- function() theme_minimal(base_size = 11, base_family = "sans") +
  theme(plot.title = element_text(face = "bold", colour = INK, size = 12),
        plot.subtitle = element_text(colour = INK2, size = 9.5),
        plot.caption = element_text(colour = MUTED, size = 8, hjust = 0),
        axis.text = element_text(colour = INK2), axis.title = element_text(colour = INK2, size = 9.5),
        panel.grid.major = element_line(colour = GRID, linewidth = 0.3), panel.grid.minor = element_blank(),
        strip.text = element_text(face = "bold", colour = INK, hjust = 0),
        legend.position = "top", legend.justification = "left", legend.title = element_blank(),
        legend.text = element_text(colour = INK2), plot.background = element_rect(fill = "white", colour = NA),
        plot.title.position = "plot", plot.caption.position = "plot")
dec <- function(lang) if (lang == "es") "," else "."
tr  <- function(x, lang) if (lang == "es") ifelse(x %in% names(val_es), unname(val_es[x]), x) else x
src_cap <- c(en = "Source: ENDES IV (INEI, Peru, 2000), own calculations. Weighted (V005).",
             es = "Fuente: ENDES IV (INEI, Peru, 2000), elaboracion propia. Ponderado (V005).")
save_fig <- function(g, name, lang, w = 7.5, h = 4.6) {

  wrap_n <- round(w * 11)
  if (!is.null(g$labels$title))    g$labels$title    <- stringr::str_wrap(g$labels$title, wrap_n * 0.85)
  if (!is.null(g$labels$subtitle)) g$labels$subtitle <- stringr::str_wrap(g$labels$subtitle, wrap_n)
  dir.create(file.path(OUT, "figuras", toupper(lang)), recursive = TRUE, showWarnings = FALSE)
  ggsave(file.path(OUT, "figuras", toupper(lang), paste0(name, ".png")), g, width = w, height = h, dpi = 300, bg = "white")
}

for (lang in c("en", "es")) {
  L <- function(en, es) if (lang == "es") es else en
  nf <- function(x, d = 2) formatC(x, format = "f", digits = d, decimal.mark = dec(lang))

  f1 <- T$T1_loadings %>% filter(dimension %in% c("Informed Choice", "Decisional Authority")) %>%
    mutate(dimension = factor(tr(dimension, lang), levels = tr(c("Informed Choice", "Decisional Authority"), lang)),
           item = tr(item, lang)) %>%
    group_by(dimension) %>% mutate(item = fct_reorder(item, lambda)) %>% ungroup()
  g1 <- ggplot(f1, aes(lambda, item)) +
    geom_col(fill = COL["blue"], width = 0.62) +
    geom_errorbarh(aes(xmin = ci.lower, xmax = ci.upper), height = 0.18, colour = INK2, linewidth = 0.4) +
    geom_text(aes(x = ci.upper + 0.015, label = nf(lambda)), hjust = 0, size = 3.1, colour = INK) +
    geom_vline(xintercept = 0.4, linetype = "dashed", colour = MUTED, linewidth = 0.4) +
    facet_wrap(~ dimension, ncol = 1, scales = "free_y") +
    scale_x_continuous(limits = c(0, 1.08), breaks = seq(0, 1, 0.2), labels = function(x) nf(x, 1), expand = c(0, 0)) +
    labs(title = L("Standardised factor loadings (WLSMV)", "Cargas factoriales estandarizadas (WLSMV)"),
         subtitle = L(sprintf("Informed Choice N = %d; Decisional Authority N = %d. Bars: 95%% CI. Dashed line: 0.40 convention.", as.integer(lavInspect(fit_ic, "ntotal")), as.integer(lavInspect(fit_da, "ntotal"))),
                      sprintf("Informed Choice N = %d; Autoridad Decisional N = %d. Barras: IC 95 %%. Linea discontinua: convencion 0,40.", nrow(ic_dat), nrow(da_dat))),
         x = L("Standardised loading (\u03bb)", "Carga estandarizada (\u03bb)"), y = NULL, caption = src_cap[[lang]]) +
    theme_tfm() + theme(panel.grid.major.y = element_blank())
  save_fig(g1, "F1_cargas_loadings", lang, h = 5.2)

  f2 <- tab_inv %>% filter(!is.na(d_cfi), d_df > 0) %>%
    mutate(lab = paste0(sub("^[A-C]\\. ", "", tr(panel, lang)), ": ", tr(model, lang)),
           lab = gsub("^Main model \\(4 items\\)|^Modelo principal \\(4 items\\)", L("Main (4 items)", "Principal (4 items)"), lab),
           lab = stringr::str_wrap(lab, 42), grouping = tr(grouping, lang))
  f2$lab <- factor(f2$lab, levels = rev(unique(f2$lab)))
  g2 <- ggplot(f2, aes(d_cfi, lab, colour = grouping)) +
    annotate("rect", xmin = -Inf, xmax = -0.01, ymin = -Inf, ymax = Inf, fill = "#f6f5f2") +
    geom_vline(xintercept = -0.01, linetype = "dashed", colour = MUTED, linewidth = 0.5) +
    geom_vline(xintercept = 0, colour = GRID, linewidth = 0.5) +
    geom_point(size = 3, position = position_dodge(width = 0.55)) +
    scale_colour_manual(values = unname(COL)) +
    scale_x_continuous(labels = function(x) nf(x, 3)) +
    labs(title = L("H2. Measurement invariance of Informed Choice", "H2. Invarianza de medicion de Informed Choice"),
         subtitle = L("\u0394CFI vs configural model. Left of the dashed line (\u0394CFI < -0.01) = invariance not supported.",
                      "\u0394CFI frente al modelo configural. A la izquierda de la linea (\u0394CFI < -0,01) = no se sostiene la invarianza."),
         x = "\u0394CFI", y = NULL, caption = src_cap[[lang]]) +
    theme_tfm() + theme(panel.grid.major.y = element_blank())
  save_fig(g2, "F2_invarianza_invariance", lang, w = 8.5, h = 4.4)

  f3 <- T$T6_H3_quartile %>% filter(group != "All (population)") %>%
    select(group, pct_below_q1_strict, pct_bottom_quartile) %>%
    pivot_longer(-group, names_to = "def", values_to = "pct") %>%
    mutate(group = factor(tr(group, lang), levels = tr(c("Reversible methods", "Sterilisation"), lang)),
           def = factor(def, levels = c("pct_below_q1_strict", "pct_bottom_quartile"),
                        labels = c(L("Strictly below Q1 (conservative)", "Estrictamente por debajo de Q1 (conservador)"),
                                   L("At or below Q1", "En Q1 o por debajo"))))
  g3 <- ggplot(f3, aes(group, pct, fill = def)) +
    geom_col(position = position_dodge(width = 0.72), width = 0.66, colour = "white", linewidth = 0.6) +
    geom_text(aes(label = paste0(nf(pct, 1), "%")), position = position_dodge(width = 0.72), vjust = -0.5, size = 3.2, colour = INK) +
    geom_hline(yintercept = 25, linetype = "dashed", colour = MUTED) +
    scale_fill_manual(values = unname(COL)) +
    scale_y_continuous(limits = c(0, 55), expand = c(0, 0), labels = function(x) paste0(x, "%")) +
    labs(title = L("H3. Success dissonance: sterilised women concentrate in the lowest Informed Choice quartile",
                   "H3. Disonancia del exito: las esterilizadas se concentran en el cuartil inferior de Informed Choice"),
         subtitle = L("All women counted as uptake = 1. Dashed line: 25% expected by chance. Test vs 25%: p < .001 under both definitions.",
                      "Todas computan como uptake = 1. Linea discontinua: 25 % esperable por azar. Contraste frente al 25 %: p < 0,001 con ambas definiciones."),
         x = NULL, y = L("% of women", "% de mujeres"), caption = src_cap[[lang]]) +
    theme_tfm() + theme(panel.grid.major.x = element_blank())
  save_fig(g3, "F3_H3_cuartil_quartile", lang, w = 8, h = 4.8)

  f4 <- bind_rows(
    T$T10_H4_logit %>% filter(model == "Joint", term != "Intercept (odds)") %>%
      transmute(panel = L("Not told sterilisation is permanent (OR)", "No informada de la permanencia (OR)"), term, est = OR, lo = ci.lower, hi = ci.upper),
    T$T13_CCI_poisson %>% filter(model == "CCI base (2 channels)", term != "Intercept (mean)") %>%
      transmute(panel = L("Restricted choice index, CCI (IRR)", "Indice de eleccion restringida, CCI (IRR)"), term, est = IRR, lo = ci.lower, hi = ci.upper)) %>%
    mutate(term = factor(tr(term, lang), levels = rev(tr(c("Indigenous language", "Rural"), lang))),
           panel = factor(panel, levels = unique(panel)))
  g4 <- ggplot(f4, aes(est, term, colour = term)) +
    geom_vline(xintercept = 1, colour = MUTED, linetype = "dashed") +
    geom_errorbarh(aes(xmin = lo, xmax = hi), height = 0.15, linewidth = 0.7) +
    geom_point(size = 3) +
    geom_text(aes(label = nf(est)), vjust = -1.1, size = 3.2, colour = INK) +
    facet_wrap(~ panel, ncol = 2) +
    scale_x_log10(labels = function(x) nf(x, 1)) +
    scale_colour_manual(values = setNames(unname(COL), tr(c("Indigenous language", "Rural"), lang)), guide = "none") +
    labs(title = L("H4. Unequal distribution: ethnicity raises restriction, rurality runs the other way",
                   "H4. Distribucion desigual: la etnia aumenta la restriccion; la ruralidad va en sentido contrario"),
         subtitle = L("Sterilised women. Joint models with ethnicity and residence; 95% CI (log scale).",
                      "Mujeres esterilizadas. Modelos conjuntos con etnia y residencia; IC 95 % (escala logaritmica)."),
         x = L("Ratio (1 = no difference)", "Razon (1 = sin diferencia)"), y = NULL, caption = src_cap[[lang]]) +
    theme_tfm() + theme(panel.grid.major.y = element_blank())
  save_fig(g4, "F4_H4_OR_IRR", lang, w = 8.5, h = 3.8)

  ch_lab <- c(regret = L("Regret", "Arrepentimiento"), by_partner = L("Decided by partner", "Decidio la pareja"),
              by_provider = L("Decided by provider", "Decidio el proveedor"),
              by_programme_fieldworker = L("Decided by programme fieldworker", "Decidio personal de campo"),
              no_other_method = L("No other method available", "No habia otro metodo"),
              material_incentive = L("Material incentive", "Incentivo material"))
  f5 <- T$T12_channels %>% select(group, all_of(names(ch_lab))) %>%
    pivot_longer(-group, names_to = "channel", values_to = "pct") %>%
    mutate(channel = factor(ch_lab[channel], levels = rev(ch_lab)),
           group = factor(tr(group, lang), levels = tr(c("Spanish", "Indigenous language"), lang)))
  g5 <- ggplot(f5, aes(pct, channel, fill = group)) +
    geom_col(position = position_dodge(width = 0.75), width = 0.7, colour = "white", linewidth = 0.6) +
    geom_text(aes(label = paste0(nf(pct, 1), "%")), position = position_dodge(width = 0.75), hjust = -0.2, size = 3, colour = INK) +
    scale_fill_manual(values = unname(COL)) +
    scale_x_continuous(limits = c(0, 40), expand = c(0, 0), labels = function(x) paste0(x, "%")) +
    labs(title = L("Free Choice: restriction channels among sterilised women, by ethnicity",
                   "Free Choice: canales de restriccion entre las esterilizadas, por etnia"),
         subtitle = L("Channels of the formative index (CCI); same denominator for all channels.",
                      "Canales del indice formativo (CCI); mismo denominador para todos los canales."),
         x = L("% of sterilised women", "% de esterilizadas"), y = NULL, caption = src_cap[[lang]]) +
    theme_tfm() + theme(panel.grid.major.y = element_blank())
  save_fig(g5, "F5_canales_channels", lang, w = 8, h = 4.6)

  f6 <- T$T9_H4_permanence_desc %>% filter(grouping != "Total") %>%
    mutate(grouping = factor(tr(grouping, lang), levels = tr(c("Ethnicity", "Residence"), lang)),
           level = factor(tr(level, lang), levels = tr(c("Spanish", "Indigenous language", "Urban", "Rural"), lang)),
           tone = ifelse(level %in% tr(c("Indigenous language", "Rural"), lang), "b", "a"))
  g6 <- ggplot(f6, aes(level, pct_not_informed, fill = tone)) +
    geom_col(width = 0.6) +
    geom_text(aes(label = paste0(nf(pct_not_informed, 1), "%\n(n = ", n, ")")), vjust = -0.3, size = 3, colour = INK, lineheight = 0.9) +
    facet_wrap(~ grouping, scales = "free_x") +
    scale_fill_manual(values = c(a = unname(COL["blue"]), b = unname(COL["orange"])), guide = "none") +
    scale_y_continuous(limits = c(0, 14), expand = c(0, 0), labels = function(x) paste0(x, "%")) +
    labs(title = L("Sterilised women not told they could not have more children (V3A01)",
                   "Esterilizadas a las que no se informo de que no podrian tener mas hijos (V3A01)"),
         x = NULL, y = L("% not informed", "% no informadas"), caption = src_cap[[lang]]) +
    theme_tfm() + theme(panel.grid.major.x = element_blank())
  save_fig(g6, "F6_permanencia_permanence", lang, w = 7.5, h = 4.4)

}

sink(file.path(OUT, "summary_lavaan.txt"))
cat("===== INFORMED CHOICE =====\n");        print(summary(fit_ic, standardized = TRUE, fit.measures = TRUE))
cat("\n===== AUTORIDAD DECISIONAL =====\n");  print(summary(fit_da, standardized = TRUE, fit.measures = TRUE))
cat("\n===== CRITERIO V632 =====\n");         print(summary(fit_crit, standardized = TRUE))
cat("\nPoisson CCI base: dispersion (Pearson X2 / gl) =", round(disp, 3), "\n")
cat("Corte del cuartil inferior (puntuacion IC):", round(q1_cut, 4), " proporcion poblacional <= corte:", round(p_pop, 4), "\n")
sink()

options(width = 220)
for (k in names(T)) { cat("\n====", titles$en[titles$key == k], "====\n"); print(as.data.frame(T[[k]])) }
cat("\nPoisson dispersion:", round(disp, 3), "| Q1 cut:", round(q1_cut, 4), "| population share in Q1:", round(p_pop, 4), "\n")
cat("\nSalidas guardadas en / outputs saved in:", OUT, "\n")

d <- endes %>%
  left_join(cci_dat %>% select(CASEID, cci_base = CCI_base), by = "CASEID") %>%
  mutate(
    esteril    = as.integer(V312 == 6),
    lengua_ind = indigenous,
    ic_full    = case_when(V3A02 == 1 & V3A04 == 1 & V3A05 == 1 ~ 1L,
                           V3A02 == 0 | V3A04 == 0 | V3A05 == 0 ~ 0L),
    free_ok    = as.integer(cci_base == 0),
    aut_parc   = if_else(!is.na(ic_full) & !is.na(free_ok), pmin(ic_full, free_ok), NA_integer_))
dis <- svydesign(ids = ~V021, strata = ~V022, weights = ~w, nest = TRUE, data = d)

options(survey.lonely.psu = "adjust")
stopifnot(exists("dis"),
          all(c("esteril", "aut_parc", "lengua_ind", "cci_base") %in% names(dis$variables)))

chk <- subset(dis, esteril == 1 & !is.na(cci_base))
cat("Control:", nrow(chk$variables), "esterilizadas,",
    sum(chk$variables$lengua_ind == 1, na.rm = TRUE), "hablantes de lengua indigena\n")

s1  <- subset(dis, esteril == 1 & !is.na(aut_parc))
N   <- nrow(s1$variables)
n   <- sum(s1$variables$lengua_ind == 1, na.rm = TRUE)
pct <- function(des) round(100 * as.numeric(coef(svymean(~aut_parc, des))), 1)
X   <- pct(s1)
Z   <- pct(subset(s1, lengua_ind == 0))
Y   <- pct(subset(s1, lengua_ind == 1))

f1 <- function(x) formatC(x, format = "f", digits = 1, decimal.mark = ",")
fN <- function(x) formatC(x, format = "d", big.mark = ".", decimal.mark = ",")

cat(sprintf("\nN = %s; X = %s %%; 100 - X = %s %%; castellanohablantes = %s %%; lengua indigena = %s %% (n = %s)\n",
            fN(N), f1(X), f1(100 - X), f1(Z), f1(Y), fN(n)))

ci_aut <- function(des) { r <- svyciprop(~aut_parc, des, method = "logit"); round(100 * c(coef(r), attr(r, "ci")), 1) }
ciX <- ci_aut(s1); ciZ <- ci_aut(subset(s1, lengua_ind == 0)); ciY <- ci_aut(subset(s1, lengua_ind == 1))
rs  <- svychisq(~aut_parc + lengua_ind, s1)
cat(sprintf("IC 95 %%: total %s-%s; castellanohablantes %s-%s; lengua indigena %s-%s. Diferencia: F = %s, p = %s\n",
            f1(ciX[2]), f1(ciX[3]), f1(ciZ[2]), f1(ciZ[3]), f1(ciY[2]), f1(ciY[3]),
            f1(unname(rs$statistic)), formatC(rs$p.value, format = "f", digits = 3, decimal.mark = ",")))

cat("\n4.3\n", sprintf(paste0(
  "Lo que la encuesta s\u00ed permite calcular es la versi\u00f3n parcial de la regla (ecuaci\u00f3n 7b), ",
  "para las mujeres esterilizadas que cuentan con las otras dos medidas (N = %s). ",
  "Como omite Full Choice, su resultado es una cota superior de la autonom\u00eda anticonceptiva (apartado 3.3). ",
  "%s %s %% de estas mujeres recibi\u00f3 las tres informaciones por las que pregunta la encuesta ",
  "y no declara ning\u00fan canal de restricci\u00f3n. El indicador 3.7.1 las contabiliza a todas como casos de \u00e9xito, ",
  "pero el %s %% incumple al menos una de las dos condiciones de la autonom\u00eda anticonceptiva ",
  "que la encuesta permite observar. Esa es, como m\u00ednimo, la distancia que separa uptake = 1 ",
  "de la autonom\u00eda anticonceptiva.\n"),
  fN(N), if (X > 50) "En total, el" else "Aun as\u00ed, solo el", f1(X), f1(100 - X)), sep = "")

cat("\n4.5\n", sprintf(paste0(
  "Entre las mujeres esterilizadas, la versi\u00f3n parcial de la regla conjuntiva (ecuaci\u00f3n 7b) ",
  "se cumple en el %s %% de las castellanohablantes y en el %s %% de las hablantes de lengua ind\u00edgena (n = %s). ",
  "La comparaci\u00f3n es interpretable porque los tres \u00edtems de informaci\u00f3n que la componen ",
  "funcionan de forma equivalente en ambos grupos (apartado 4.4).%s\n"),
  f1(Z), f1(Y), fN(n),
  if (Y < Z) paste0(" La concentraci\u00f3n de la falta de informaci\u00f3n y de las restricciones ",
                    "en las hablantes de lengua ind\u00edgena se resume as\u00ed en una sola cifra.") else ""), sep = "")

cat("\nConclusiones\n", sprintf(paste0(
  "Incluso en su versi\u00f3n parcial, que omite Full Choice y es, por tanto, una cota superior de la autonom\u00eda, ",
  "%sel %s %% de las mujeres esterilizadas, y el %s %% de las hablantes de lengua ind\u00edgena, ",
  "cumple las dos condiciones observables, frente al 100 %% que registra uptake = 1.\n"),
  if (X > 50) "" else "solo ", f1(X), f1(Y)), sep = "")

acc_map <- c(
  "Metodos" = "M\u00e9todos", "metodos" = "m\u00e9todos", "Metodo" = "M\u00e9todo", "metodo" = "m\u00e9todo",
  "Indices" = "\u00cdndices", "indices" = "\u00edndices", "Indice" = "\u00cdndice", "indice" = "\u00edndice",
  "Informacion" = "Informaci\u00f3n", "informacion" = "informaci\u00f3n", "Medicion" = "Medici\u00f3n", "medicion" = "medici\u00f3n",
  "Regresion" = "Regresi\u00f3n", "regresion" = "regresi\u00f3n", "logistica" = "log\u00edstica", "Puntuacion" = "Puntuaci\u00f3n",
  "puntuacion" = "puntuaci\u00f3n", "poblacion" = "poblaci\u00f3n", "Poblacion" = "Poblaci\u00f3n", "proporcion" = "proporci\u00f3n",
  "Proporcion" = "Proporci\u00f3n", "Esterilizacion" = "Esterilizaci\u00f3n", "esterilizacion" = "esterilizaci\u00f3n",
  "indigena" = "ind\u00edgena", "Version" = "Versi\u00f3n", "version" = "versi\u00f3n", "Educacion" = "Educaci\u00f3n",
  "educacion" = "educaci\u00f3n", "anos" = "a\u00f1os", "Ano" = "A\u00f1o", "ano" = "a\u00f1o", "explicacion" = "explicaci\u00f3n",
  "Explicacion" = "Explicaci\u00f3n", "atencion" = "atenci\u00f3n", "Atencion" = "Atenci\u00f3n", "decision" = "decisi\u00f3n",
  "Decision" = "Decisi\u00f3n", "comparacion" = "comparaci\u00f3n", "eleccion" = "elecci\u00f3n", "restricciones" = "restricciones",
  "restriccion" = "restricci\u00f3n", "Restriccion" = "Restricci\u00f3n", "expropiacion" = "expropiaci\u00f3n",
  "Expropiacion" = "Expropiaci\u00f3n", "valoracion" = "valoraci\u00f3n", "Valoracion" = "Valoraci\u00f3n", "segun" = "seg\u00fan",
  "Estadistico" = "Estad\u00edstico", "Categoria" = "Categor\u00eda", "Metrica" = "M\u00e9trica", "linea" = "l\u00ednea",
  "Linea" = "L\u00ednea", "Perdida" = "P\u00e9rdida", "perdida" = "p\u00e9rdida", "items" = "\u00edtems", "Items" = "\u00cdtems",
  "item" = "\u00edtem", "Item" = "\u00cdtem", "Especificacion" = "Especificaci\u00f3n", "Relacion" = "Relaci\u00f3n",
  "Dimension" = "Dimensi\u00f3n", "practicamente" = "pr\u00e1cticamente", "diseno" = "dise\u00f1o", "Diseno" = "Dise\u00f1o",
  "queria" = "quer\u00eda", "ningun" = "ning\u00fan", "Ningun" = "Ning\u00fan", "logaritmica" = "logar\u00edtmica",
  "razon" = "raz\u00f3n", "Razon" = "Raz\u00f3n", "Codigo" = "C\u00f3digo", "codigo" = "c\u00f3digo", "mas" = "m\u00e1s",
  "Ecuacion" = "Ecuaci\u00f3n", "ecuacion" = "ecuaci\u00f3n", "Paridad" = "Paridad", "conjuncion" = "conjunci\u00f3n",
  "Si" = "S\u00ed", "minimo" = "m\u00ednimo", "Exactamente" = "Exactamente", "medico" = "m\u00e9dico", "unilateral" = "unilateral",
  "Fragmentacion" = "Fragmentaci\u00f3n", "fragmentacion" = "fragmentaci\u00f3n", "Distribucion" = "Distribuci\u00f3n",
  "Prevalencia" = "Prevalencia", "Ausencia" = "Ausencia", "comun" = "com\u00fan", "Tambien" = "Tambi\u00e9n",
  "Correlacion" = "Correlaci\u00f3n", "correlacion" = "correlaci\u00f3n", "anticoncepcion" = "anticoncepci\u00f3n",
  "Agrupamiento" = "Agrupamiento", "parametro" = "par\u00e1metro", "Parametros" = "Par\u00e1metros", "estandar" = "est\u00e1ndar",
  "Analisis" = "An\u00e1lisis", "analisis" = "an\u00e1lisis", "desinformacion" = "desinformaci\u00f3n",
  "Termino" = "T\u00e9rmino", "validos" = "v\u00e1lidos", "concentracion" = "concentraci\u00f3n", "Concentracion" = "Concentraci\u00f3n", "Estimacion" = "Estimaci\u00f3n", "estimacion" = "estimaci\u00f3n", "despues" = "despu\u00e9s",
  "Despues" = "Despu\u00e9s", "numero" = "n\u00famero", "Numero" = "N\u00famero", "opcion" = "opci\u00f3n", "Reflexiva" = "Reflexiva", "Relacion" = "Relaci\u00f3n", "Panel" = "Panel")
acc <- function(x) {
  for (w in names(acc_map)) x <- gsub(paste0("\\b", w, "\\b"), acc_map[[w]], x, perl = TRUE)
  x <- gsub("'si'", "'s\u00ed'", x, fixed = TRUE)
  gsub("S325A: usa el m\u00e9todo", "S325A: \u00bfusa el m\u00e9todo", x, fixed = TRUE)
}

sel <- c("T1_loadings", "T2_fit", "T5a_H2_invariance_ethnicity", "T5b_H2_invariance_residence",
         "T19_S325FB_credibility", "T18_full_choice", "T7_H3_tests", "T8_H3_regression",
         "T10_H4_logit", "T13_CCI_poisson", "T7b_partial_rule", "T14_loss", "T17_loss_by_period")

T_es$T7b_partial_rule <- tibble(
  Grupo = c("Todas las esterilizadas", "Castellanohablantes", "Hablantes de lengua indigena"),
  n = c(N, sum(s1$variables$lengua_ind == 0, na.rm = TRUE), n),
  `% cumple (7b)` = c(ciX[1], ciZ[1], ciY[1]),
  `IC95% inf.` = c(ciX[2], ciZ[2], ciY[2]),
  `IC95% sup.` = c(ciX[3], ciZ[3], ciY[3]),
  `Diferencia (Rao-Scott)` = c("", gsub(".", ",", sprintf("F = %.2f; p = %.3f", unname(rs$statistic), rs$p.value), fixed = TRUE), ""))
titles <- bind_rows(titles, tibble(key = "T7b_partial_rule", en = "",
  es = "Tabla 7b. Version parcial de la regla conjuntiva (ecuacion 7b): esterilizadas que recibieron las tres informaciones y no declaran ningun canal de restriccion (% ponderados)"))

T_es$T1_loadings <- T_es$T1_loadings %>% filter(!grepl("S325FJ|sensibilidad", Dimension))
T_es$T2_fit <- T_es$T2_fit %>% filter(!grepl("S325FJ|sensibilidad", Modelo))
T_es$T5a_H2_invariance_ethnicity <- T_es$T5a_H2_invariance_ethnicity %>% filter(!grepl("^C\\.", Panel))
T_es$T5b_H2_invariance_residence <- T_es$T5b_H2_invariance_residence %>% filter(!grepl("^C\\.", Panel))
T_es$T8_H3_regression <- T_es$T8_H3_regression %>% filter(Modelo %in% c("Ecuacion (9): metodo + lengua", "Ajustado"))
drop_cols <- c("n grupo 0", "n grupo 1", "\u0394RMSEA", "RMSEA IC inf.", "RMSEA IC sup.")

notas <- c(
  T1_loadings = "Cargas estandarizadas (WLSMV, ponderado). El modelo de 4 \u00edtems es el principal; el de 3 \u00edtems factuales es la especificaci\u00f3n de robustez del apartado 4.4.",
  T2_fit = "\u00cdndices escalados. El modelo de 3 \u00edtems est\u00e1 exactamente identificado (gl = 0), por lo que su ajuste se eval\u00faa en el an\u00e1lisis multigrupo (Tablas 4.3 y 4.4). Correlaci\u00f3n de la Autoridad Decisional con el criterio externo V632: r = 0,182 (IC 95 % 0,149\u20130,215; N = 10.941).",
  T5a_H2_invariance_ethnicity = "Grupo 0 = castellano (n = 4.146); grupo 1 = lengua ind\u00edgena (n = 462). \u0394CFI y \u0394\u03c7\u00b2 respecto del modelo configural del mismo panel.",
  T5b_H2_invariance_residence = "Grupo 0 = urbana (n = 2.740); grupo 1 = rural (n = 1.873). \u0394CFI y \u0394\u03c7\u00b2 respecto del modelo configural del mismo panel.",
  T8_H3_regression = "La ecuaci\u00f3n (9) incluye solo el m\u00e9todo y la lengua; el modelo ajustado a\u00f1ade residencia, edad y educaci\u00f3n. Errores est\u00e1ndar seg\u00fan el dise\u00f1o.",
  T13_CCI_poisson = "La fila \u00absolo expropiaci\u00f3n\u00bb estima la ecuaci\u00f3n (11) sin el canal de arrepentimiento; su coeficiente es una raz\u00f3n de riesgos (RR).",
  T7b_partial_rule = "InformedChoice = 1 si respondi\u00f3 s\u00ed a V3A02, V3A04 y V3A05; FreeChoice = 1 si CCI base = 0. Esterilizadas de la muestra del \u00edndice con ambas medidas (N = 1.292). IC 95 % seg\u00fan el dise\u00f1o.",
  T14_loss = "Tablas 4.12 y 4.13 sin ponderar: describen a cu\u00e1ntas mujeres se formul\u00f3 cada pregunta.")

fmt_tab <- function(df) {
  df <- df[, setdiff(names(df), drop_cols), drop = FALSE]
  df %>% mutate(across(where(is.numeric), function(x) vapply(x, function(e)
    if (is.na(e)) "" else gsub(".", ",", format(e, scientific = FALSE, digits = 10, drop0trailing = TRUE), fixed = TRUE), "")),
    across(where(is.character), acc)) %>%
    setNames(acc(names(.)))
}

set_flextable_defaults(font.family = "Times New Roman", font.size = 8, padding = 2, na_str = "")
land <- prop_section(page_size = page_size(orient = "landscape"), type = "nextPage")
port <- prop_section(page_size = page_size(orient = "portrait"), type = "nextPage")
h1 <- function(doc, txt) body_add_fpar(doc, fpar(ftext(txt, fp_text(font.family = "Times New Roman", font.size = 13, bold = TRUE)), fp_p = fp_par(padding.bottom = 6)))
h3 <- function(doc, txt) body_add_fpar(doc, fpar(ftext(txt, fp_text(font.family = "Times New Roman", font.size = 10, bold = TRUE)), fp_p = fp_par(padding.top = 10, padding.bottom = 3)))
fuente <- "Fuente: elaboraci\u00f3n propia con datos de la ENDES 2000 (INEI, 2000). Estimaciones ponderadas (V005) salvo indicaci\u00f3n; las n son recuentos sin ponderar."

doc <- read_docx() %>%
  h1("Anexo 4: Tablas complementarias") %>%
  body_add_par(paste0("Las tablas recogen los resultados completos de los modelos que se resumen en el cap\u00edtulo 4. ",
                      "Todas las estimaciones se ponderan con el peso muestral (V005); las proporciones y regresiones ",
                      "incorporan el dise\u00f1o complejo (conglomerados V021, estratos V022). Los tama\u00f1os muestrales ",
                      "se presentan sin ponderar."),
               style = "Normal")
for (i in seq_along(sel)) {
  k <- sel[i]
  ttl <- titles$es[titles$key == k]
  ttl <- acc(sub("^Tabla [0-9a-z]+\\. ", "", ttl))
  ft <- flextable(fmt_tab(T_es[[k]])) %>% bold(part = "header") %>% autofit() %>% fit_to_width(9.3)
  doc <- doc %>% h3(sprintf("Tabla 4.%d. %s", i, ttl)) %>% body_add_flextable(ft)
  if (!is.na(notas[k])) doc <- body_add_par(doc, paste("Nota:", notas[[k]]), style = "Normal")
  doc <- body_add_par(doc, fuente, style = "Normal")
}
esc <- function(x) { x <- gsub("&", "&amp;", x, fixed = TRUE); x <- gsub("<", "&lt;", x, fixed = TRUE); gsub(">", "&gt;", x, fixed = TRUE) }
html_tab <- function(df) {
  hdr <- paste0("<tr>", paste0("<th>", esc(names(df)), "</th>", collapse = ""), "</tr>")
  rows <- apply(df, 1, function(r) paste0("<tr>", paste0("<td>", esc(r), "</td>", collapse = ""), "</tr>"))
  paste0("<table>", hdr, paste(rows, collapse = ""), "</table>")
}
html_parts <- c("<!doctype html><html lang='es'><head><meta charset='utf-8'><title>Anexo 4</title><style>",
  "body{font-family:'Times New Roman',serif;font-size:11pt;max-width:1100px;margin:24px auto;padding:0 16px;color:#000;background:#fff}",
  "table{border-collapse:collapse;margin:6px 0 4px 0;font-size:9pt}th,td{border:1px solid #000;padding:2px 6px;text-align:left;vertical-align:top}",
  "th{font-weight:bold}p.t{font-weight:bold;margin:18px 0 4px 0}p.n{margin:2px 0;font-size:9.5pt}</style></head><body>",
  "<h2>Anexo 4: Tablas complementarias</h2>",
  paste0("<p>Las tablas recogen los resultados completos de los modelos que se resumen en el cap\u00edtulo 4. ",
         "Todas las estimaciones se ponderan con el peso muestral (V005); las proporciones y regresiones incorporan el dise\u00f1o complejo ",
         "(conglomerados V021, estratos V022). Los tama\u00f1os muestrales se presentan sin ponderar.</p>"))
for (i in seq_along(sel)) {
  k <- sel[i]
  ttl <- acc(sub("^Tabla [0-9a-z]+\\. ", "", titles$es[titles$key == k]))
  html_parts <- c(html_parts, sprintf("<p class='t'>Tabla 4.%d. %s</p>", i, esc(ttl)), html_tab(fmt_tab(T_es[[k]])))
  if (!is.na(notas[k])) html_parts <- c(html_parts, sprintf("<p class='n'>Nota: %s</p>", esc(notas[[k]])))
  html_parts <- c(html_parts, sprintf("<p class='n'>%s</p>", esc(fuente)))
}
html_parts <- c(html_parts, "</body></html>")
writeLines(enc2utf8(html_parts), file.path(if (exists("args_anx") && length(args_anx) >= 2) args_anx[2] else OUT, "Anexo4_tablas.html"), useBytes = TRUE)

doc <- body_end_block_section(doc, block_section(land))
print(doc, target = file.path(OUT, "Anexo4_tablas.docx"))

self_path <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
if (length(self_path) == 0 && requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable())
  self_path <- rstudioapi::getSourceEditorContext()$path
if (length(self_path) == 1 && nzchar(self_path) && file.exists(self_path)) {
  code <- readLines(self_path, encoding = "UTF-8")
  doc5 <- read_docx() %>%
    h1("Anexo 5: C\u00f3digo de R y paquete de replicaci\u00f3n") %>%
    body_add_par(paste0("El an\u00e1lisis se reproduce con un \u00fanico script que parte de los archivos originales del INEI ",
                        "(m\u00f3dulos 66 [rec0111], 67 [REC22312], 71 [REC567_1] y 73 [REC84_91] de la ENDES 2000) y genera ",
                        "todas las tablas y figuras del trabajo, en espa\u00f1ol y en ingl\u00e9s. Requiere R (4.3 o posterior) y los paquetes ",
                        "tidyverse, haven, lavaan (0.6-21), semTools, survey, sandwich, lmtest, openxlsx, officer y flextable."), style = "Normal") %>%
    body_add_par("Ejecuci\u00f3n: Rscript TFM_completo.R <carpeta con las carpetas 35-Modulo*> <carpeta de salida>", style = "Normal")
  for (ln in code) doc5 <- body_add_fpar(doc5, fpar(ftext(if (nzchar(ln)) ln else " ", fp_text(font.family = "Courier New", font.size = 6.5)),
                                                    fp_p = fp_par(padding = 0, line_spacing = 1)))
  print(doc5, target = file.path(OUT, "Anexo5_codigo.docx"))
}
cat("\nSalidas guardadas en:", OUT, "\n")
