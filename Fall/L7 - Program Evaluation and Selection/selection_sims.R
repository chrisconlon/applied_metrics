# Simulations, figures, and tables for Session 12: sample selection (Heckman).
#   selection.tex (Lecture 12c)
# Running example: a retail chain screens 3,000 candidate sites and opens stores at
# some of them. Sales are observed only where a store opened. The chain opens where it
# expects strong demand, including demand we do not see (rho > 0).
#   selection:  open* = -0.3 + 0.6 income - 0.8 permit_delay + u
#   outcome:    sales  =  5.0 + 1.0 income + e        (sales in $10k / week)
#   (e, u) bivariate normal, sd(e) = 1.5, sd(u) = 1, corr = 0.6.
# permit_delay (standardized months to get a permit) shifts opening, not sales once
# open: the exclusion restriction. All data simulated with known truth.
# Run:  Rscript selection_sims.R   (needs sampleSelection; ~1 min)

suppressPackageStartupMessages({ library(sampleSelection) })
set.seed(20261203)
pdf_open <- function(f, w = 7, h = 4.2) pdf(f, width = w, height = h, pointsize = 11)
col1 <- "#1f4e79"; col2 <- "#bb0000"; col3 <- "#e69f00"; grey <- "grey55"
write_tab <- function(file, header, rows, align) {
  con <- file(file, "w")
  writeLines(sprintf("\\begin{tabular}{%s}\\toprule", align), con)
  writeLines(paste0(header, " \\\\ \\midrule"), con)
  for (r in rows) writeLines(if (r == "\\midrule" || endsWith(r, "\\\\")) r else paste0(r, " \\\\"), con)
  writeLines("\\bottomrule\\end{tabular}", con); close(con)
}
fmt <- function(x, d = 3) formatC(x, format = "f", digits = d)
pse <- function(x, d = 3) paste0("(", fmt(x, d), ")")

N <- 3000; rho <- 0.6; sig <- 1.5; b_inc <- 1.0
draw_errors <- function(n, normal = TRUE) {
  z1 <- rnorm(n); z2 <- rnorm(n)
  u0 <- z1; e0 <- rho * z1 + sqrt(1 - rho^2) * z2         # corr(e0, u0) = rho
  if (!normal) {                                          # skewed: centered, scaled chi-square(2)-like
    u0 <- (exp(u0) - exp(0.5)) / sqrt((exp(1) - 1) * exp(1))
    e0 <- (exp(e0) - exp(0.5)) / sqrt((exp(1) - 1) * exp(1))
  }
  list(u = u0, e = sig * e0)
}
simulate <- function(n = N, normal = TRUE) {
  income <- rnorm(n); delay <- rnorm(n); er <- draw_errors(n, normal)
  open <- as.integer(-0.3 + 0.6 * income - 0.8 * delay + er$u > 0)
  sales_star <- 5 + b_inc * income + er$e
  data.frame(income, delay, open, sales_star, sales = ifelse(open == 1, sales_star, NA))
}
two_step <- function(d, excl = TRUE) {
  sel <- if (excl) open ~ income + delay else open ~ income
  pr <- glm(sel, binomial("probit"), d)
  zi <- predict(pr, type = "link"); d$imr <- dnorm(zi) / pnorm(zi)
  o <- lm(sales ~ income + imr, d, subset = open == 1)
  c(coef(o)["income"], cor_imr = cor(d$imr[d$open == 1], d$income[d$open == 1]))
}

# ---- One sample: the table in the deck ---------------------------------------------
d <- simulate()
cat(sprintf("Opened %.1f%% of sites\n", 100 * mean(d$open)))
ols_open <- lm(sales ~ income, d, subset = open == 1)
ols_star <- lm(sales_star ~ income, d)                     # infeasible: sales at every site
h_noex <- heckit(open ~ income, sales ~ income, d)          # two-step, corrected SEs
h_ex   <- heckit(open ~ income + delay, sales ~ income, d)
ml_ex  <- selection(open ~ income + delay, sales ~ income, d, method = "ml")
gc <- function(m, nm) { s <- summary(m)$estimate[m$param$index$betaO, ]; s[nm, 1:2] }   # outcome equation
inc <- rbind(summary(ols_open)$coef["income", 1:2], gc(h_noex, "income"), gc(h_ex, "income"),
             gc(ml_ex, "income"), summary(ols_star)$coef["income", 1:2])
rh <- c(NA, coef(h_noex)["rho"], coef(h_ex)["rho"], coef(ml_ex)["rho"], NA)
d$imr_noex <- { z <- predict(glm(open ~ income, binomial("probit"), d), type = "link"); dnorm(z) / pnorm(z) }
r_noex <- cor(d$imr_noex[d$open == 1], d$income[d$open == 1])
d$imr_ex <- { z <- predict(glm(open ~ income + delay, binomial("probit"), d), type = "link"); dnorm(z) / pnorm(z) }
r_ex <- cor(d$imr_ex[d$open == 1], d$income[d$open == 1])
print(cbind(inc, rho = rh)); cat(sprintf("corr(IMR, income) among open: no excl %.3f, excl %.3f\n", r_noex, r_ex))
write_tab("tab_sel_one.tex",
  " & OLS & Two-step & Two-step & FIML & OLS, all sites \\\\ & open stores & no exclusion & delay excluded & delay excluded & (infeasible)",
  c(sprintf("Income (truth $= 1.0$) & %s & %s & %s & %s & %s", fmt(inc[1, 1]), fmt(inc[2, 1]), fmt(inc[3, 1]), fmt(inc[4, 1]), fmt(inc[5, 1])),
    sprintf(" & %s & %s & %s & %s & %s", pse(inc[1, 2]), pse(inc[2, 2]), pse(inc[3, 2]), pse(inc[4, 2]), pse(inc[5, 2])),
    sprintf("$\\hat\\rho$ (truth $= 0.6$) & & %s & %s & %s & ", fmt(rh[2], 2), fmt(rh[3], 2), fmt(rh[4], 2)),
    sprintf("corr($\\hat\\lambda_i$, income), open stores & & %s & %s & & ", fmt(r_noex), fmt(r_ex)),
    sprintf("Stores used & %d & %d & %d & %d & %d", sum(d$open), sum(d$open), sum(d$open), sum(d$open), N)),
  "lccccc")

# ---- Figure: the inverse Mills ratio is nearly linear over the usual index range ----
zg <- seq(-3, 3, length.out = 400); lam <- dnorm(zg) / pnorm(zg)
zi <- predict(glm(open ~ income, binomial("probit"), d), type = "link")[d$open == 1]
rng <- quantile(zi, c(0.01, 0.99))
pdf_open("fig_sel_imr.pdf")
par(mar = c(4, 4, 1, 1))
plot(zg, lam, type = "n", xlab = expression("selection index " * z * "'" * hat(gamma)),
     ylab = expression(lambda(z) == phi(z) / Phi(z)), ylim = c(0, 3.5))
rect(rng[1], -1, rng[2], 5, col = "grey92", border = NA)
in_r <- zg >= rng[1] & zg <= rng[2]
lf <- lm(lam[in_r] ~ zg[in_r])
lines(zg, lam, lwd = 3, col = col1)
abline(lf, lwd = 2, lty = 2, col = col2)
text(mean(rng), 3.2, "open stores'\nindex range\n(1st-99th pct.)", cex = 0.8)
legend("bottomleft", bty = "n", legend = c("inverse Mills ratio", "straight line fit over shaded range"),
       col = c(col1, col2), lwd = c(3, 2), lty = c(1, 2))
dev.off()
cat(sprintf("Linear fit R^2 of IMR over shaded range: %.4f\n", summary(lf)$r.squared))

# ---- Monte Carlo: normal vs skewed errors, with and without the exclusion ----------
R <- 300
mc <- function(normal) {
  out <- t(replicate(R, {
    dd <- simulate(normal = normal)
    c(ols = unname(coef(lm(sales ~ income, dd, subset = open == 1))["income"]),
      noex = unname(two_step(dd, FALSE)[1]), ex = unname(two_step(dd, TRUE)[1]))
  }))
  rbind(mean = colMeans(out), sd = apply(out, 2, sd), rmse = sqrt(colMeans((out - b_inc)^2)))
}
mn <- mc(TRUE); ms <- mc(FALSE)
print(mn); print(ms)
mrow <- function(lab, m, j) sprintf("%s & %s & %s & %s", lab, fmt(m["mean", j]), fmt(m["sd", j]), fmt(m["rmse", j]))
write_tab("tab_sel_mc.tex", "Estimator of the income effect (truth $= 1.0$) & Mean & SD & RMSE",
  c("\\multicolumn{4}{l}{\\textit{Errors bivariate normal (the model is right)}}\\\\",
    mrow("\\quad OLS on open stores", mn, "ols"), mrow("\\quad Heckman, no exclusion", mn, "noex"),
    mrow("\\quad Heckman, permit delay excluded", mn, "ex"),
    "\\midrule",
    "\\multicolumn{4}{l}{\\textit{Errors skewed (same correlation; normality fails)}}\\\\",
    mrow("\\quad OLS on open stores", ms, "ols"), mrow("\\quad Heckman, no exclusion", ms, "noex"),
    mrow("\\quad Heckman, permit delay excluded", ms, "ex")),
  "lccc")
