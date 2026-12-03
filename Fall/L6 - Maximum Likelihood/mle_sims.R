# Simulations, figures, and tables for Session 12: MLE and binary choice.
#   L6a - MLE              (Part A: curvature = precision; Hessian vs sandwich SEs)
#   L6b - Logit/Probit     (Part B: churn with known AMEs; confusion matrix; FE logit)
# All data are simulated with known ground truth.  Run:  Rscript mle_sims.R
# Produces fig_*.pdf and tab_*.tex used by the decks.

# Dependencies: fixest, plus survival (ships with R). Nothing else.
suppressPackageStartupMessages({ library(fixest); library(survival) })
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

# ==========================================================================
# Part A1. Minutes between customer arrivals at a store: Exp(lambda), lambda = 0.5/min.
#   Log likelihood: l(lambda) = n ln(lambda) - lambda * sum(y).  MLE = 1 / ybar.
#   Plot l(lambda) - l(lambda_hat) for n = 20 and n = 200: curvature is precision.
# ==========================================================================
lam0 <- 0.5
y_all <- rexp(200, lam0)
ll <- function(lam, y) length(y) * log(lam) - lam * sum(y)
grid <- seq(0.2, 1.0, length.out = 400)
pdf_open("fig_mle_curvature.pdf")
par(mar = c(4, 4, 1, 1))
plot(NA, xlim = range(grid), ylim = c(-12, 0.5), xlab = expression(lambda ~ "(arrivals per minute)"),
     ylab = expression(ell(lambda) - ell(hat(lambda))))
for (k in 1:2) {
  y <- if (k == 1) y_all[1:20] else y_all
  lh <- 1 / mean(y)
  lines(grid, ll(grid, y) - ll(lh, y), lwd = 2.5, col = c(col2, col1)[k])
  segments(lh, -12, lh, 0, lty = 3, col = c(col2, col1)[k])
}
abline(h = -1.92, lty = 2, col = grey); abline(v = lam0, lwd = 1.5)
text(0.98, -1.5, "LR 95% cutoff: -1.92", adj = 1, col = grey, cex = 0.85)
legend("bottomright", bty = "n", legend = c("n = 20", "n = 200", "truth"),
       col = c(col2, col1, "black"), lwd = c(2.5, 2.5, 1.5))
dev.off()

# ==========================================================================
# Part A2. Same MLE when the model is wrong. Truth: customers differ, so gaps are
#   Gamma(shape k, rate k*lambda): same mean 1/lambda, variance 1/(k lambda^2).
#   The exponential MLE 1/ybar is still consistent for lambda; the Hessian SE
#   lambda/sqrt(n) is wrong by sqrt(1/k). Sandwich: H^-1 (sum s_i^2) H^-1.
# ==========================================================================
mc_se <- function(k, n = 200, R = 2000) {
  out <- t(replicate(R, {
    y <- rgamma(n, shape = k, rate = k * lam0)
    lh <- 1 / mean(y)
    se_h <- lh / sqrt(n)                         # -H^-1 = lambda^2 / n
    s <- 1 / lh - y                              # scores
    se_s <- sqrt(sum(s^2)) / (n / lh^2)          # H^-1 (sum s^2) H^-1
    c(lh, se_h, se_s, abs(lh - lam0) < 1.96 * se_h, abs(lh - lam0) < 1.96 * se_s)
  }))
  c(mean(out[, 1]), sd(out[, 1]), colMeans(out[, 2:5]))
}
r_exp <- mc_se(1); r_od <- mc_se(0.4)
cat("MLE SE table (mean, MC sd, avg Hessian SE, avg sandwich SE, cover H, cover S):\n")
print(rbind(exponential = r_exp, overdispersed = r_od))
row <- function(lab, r) sprintf("%s & %s & %s & %s & %s & %s & %s", lab, fmt(r[1]), fmt(r[2]), fmt(r[3]),
                                fmt(r[4]), fmt(r[5], 2), fmt(r[6], 2))
write_tab("tab_mle_se.tex",
  "Data really are & mean $\\hat\\lambda$ & sd over draws & Hessian SE & Sandwich SE & cover (H) & cover (S)",
  c(row("exponential (model right)", r_exp), row("overdispersed, $k = 0.4$", r_od)), "lcccccc")

# ==========================================================================
# Part B1. Subscription churn. Latent-logit truth:
#   Pr(churn) = Lambda(-1.6 + 0.9 price - 0.7 usage + 0.3 tenure_short)
#   price = 1 if the subscriber saw a price increase (40%).
#   Estimand: AME of price (discrete change), computed from the truth.
# ==========================================================================
N <- 5000
price <- rbinom(N, 1, 0.4); usage <- rnorm(N); short <- rbinom(N, 1, 0.5)
idx <- function(p) -1.6 + 0.9 * p - 0.7 * usage + 0.3 * short
churn <- rbinom(N, 1, plogis(idx(price)))
dB <- data.frame(churn, price, usage, short)
true_ame <- mean(plogis(idx(1)) - plogis(idx(0)))
true_ame_usage <- mean(dlogis(idx(price)) * -0.7)
cat(sprintf("Churn rate %.3f; true AME price %.4f; true AME usage %.4f\n", mean(churn), true_ame, true_ame_usage))
f <- churn ~ price + usage + short
lpm <- feols(f, dB, vcov = "hetero")
pro <- feglm(f, dB, family = binomial("probit"))
lgt <- feglm(f, dB, family = binomial("logit"))
ame_price <- function(m, link) {
  b <- coef(m); X1 <- cbind(1, 1, usage, short); X0 <- cbind(1, 0, usage, short)
  if (link == "id") return(unname(b["price"]))
  Fn <- if (link == "probit") pnorm else plogis
  mean(Fn(X1 %*% b) - Fn(X0 %*% b))
}
ame_usage <- function(m, link) {
  b <- coef(m); xb <- cbind(1, price, usage, short) %*% b
  if (link == "id") return(unname(b["usage"]))
  fn <- if (link == "probit") dnorm else dlogis
  mean(fn(xb) * b["usage"])
}
cf <- rbind(coef(lpm), coef(pro), coef(lgt))
ames <- c(ame_price(lpm, "id"), ame_price(pro, "probit"), ame_price(lgt, "logit"))
ameu <- c(ame_usage(lpm, "id"), ame_usage(pro, "probit"), ame_usage(lgt, "logit"))
out01 <- mean(fitted(lpm) < 0 | fitted(lpm) > 1)
cat("coefs:\n"); print(cf); cat("AME price:", ames, " AME usage:", ameu, " LPM out of [0,1]:", out01, "\n")
write_tab("tab_churn.tex", " & Truth & LPM & Probit & Logit",
  c(sprintf("Coefficient on price & 0.900 (logit) & %s & %s & %s", fmt(cf[1, 2]), fmt(cf[2, 2]), fmt(cf[3, 2])),
    sprintf("Coefficient on usage & $-0.700$ (logit) & %s & %s & %s", fmt(cf[1, 3]), fmt(cf[2, 3]), fmt(cf[3, 3])),
    "\\midrule",
    sprintf("AME of price (discrete change) & %s & %s & %s & %s", fmt(true_ame), fmt(ames[1]), fmt(ames[2]), fmt(ames[3])),
    sprintf("AME of usage & %s & %s & %s & %s", fmt(true_ame_usage), fmt(ameu[1]), fmt(ameu[2]), fmt(ameu[3])),
    sprintf("Share of fitted values outside $[0,1]$ & & %s & 0 & 0", fmt(out01))),
  "lcccc")

# Part B2. Confusion matrix on the churn data, at 0.5 and at the base rate.
p_hat <- fitted(lgt)
conf <- function(th) { yhat <- as.integer(p_hat >= th)
  c(tn = sum(yhat == 0 & churn == 0), fp = sum(yhat == 1 & churn == 0),
    fn = sum(yhat == 0 & churn == 1), tp = sum(yhat == 1 & churn == 1)) }
c50 <- conf(0.5); cbr <- conf(mean(churn))
cat("confusion @0.5:", c50, "  @base rate:", cbr, "\n")
crow <- function(lab, cc) sprintf("%s & %d & %d & %d & %d & %s & %s & %s", lab, cc["tp"], cc["fn"], cc["fp"], cc["tn"],
  fmt((cc["tp"] + cc["tn"]) / N, 2), fmt(cc["tp"] / (cc["tp"] + cc["fn"]), 2), fmt(cc["fp"] / (cc["fp"] + cc["tn"]), 2))
write_tab("tab_confusion.tex",
  "Threshold & TP & FN & FP & TN & Accuracy & TPR (recall) & FPR",
  c(crow("0.50", c50), crow(sprintf("base rate (%s)", fmt(mean(churn), 2)), cbr),
    sprintf("Predict nobody churns & 0 & %d & 0 & %d & %s & 0.00 & 0.00", sum(churn), sum(1 - churn), fmt(1 - mean(churn), 2))),
  "lccccccc")

# ==========================================================================
# Part B3. Incidental parameters. Customers i = 1..500, periods t = 1..T, customer
#   effect alpha_i correlated with x. Logit truth beta = 1.
#   Compare: logit with customer dummies (feglm), conditional logit (clogit), LPM FE.
# ==========================================================================
fe_mc <- function(TT, n = 500, R = 100) {
  res <- t(replicate(R, {
    a <- rnorm(n); id <- rep(1:n, each = TT)
    x <- rnorm(n * TT) + 0.5 * a[id]
    y <- rbinom(n * TT, 1, plogis(a[id] + x))
    dd <- data.frame(id, x, y)
    b_fe <- coef(feglm(y ~ x | id, dd, family = binomial("logit"), notes = FALSE))["x"]
    b_cl <- coef(clogit(y ~ x + strata(id), dd))["x"]
    c(b_fe, b_cl)
  }))
  colMeans(res)
}
fe_tab <- t(sapply(c(2, 4, 10), fe_mc))
cat("FE logit MC (T = 2, 4, 10): dummies, conditional\n"); print(fe_tab)
write_tab("tab_felogit.tex", "Periods per customer $T$ & Logit with customer dummies & Conditional logit & Truth",
  sprintf("%d & %s & %s & 1.000", c(2, 4, 10), fmt(fe_tab[, 1]), fmt(fe_tab[, 2])), "cccc")
