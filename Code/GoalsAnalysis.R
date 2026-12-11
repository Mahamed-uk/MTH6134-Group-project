# ============================================================
# Q2: Home advantage, opponent strength and Ashford's goals
# Poisson GLMs for goals scored and goals conceded
# Data: ashford_matches.csv (home_away, goals_scored, goals_conceded, opponent_rank)
# ============================================================

library(MASS)   # profile-likelihood confint() for glm on older R versions

d <- read.csv("ashford_matches.csv")

d$home_away <- factor(d$home_away, levels = c("Away", "Home"))   # Away = reference
d$rank10    <- d$opponent_rank / 10                               # rank per 10 places
d$band      <- cut(d$opponent_rank, breaks = c(0, 6, 12, 24),
                   labels = c("Top", "Middle", "Bottom"))

# ------------------------------------------------------------
# Descriptive tables (Tables 3 and 4)
# ------------------------------------------------------------
goals_table <- function(group) {
  data.frame(
    Matches   = tapply(d$goals_scored,   group, length),
    Scored    = tapply(d$goals_scored,   group, sum),
    PerMatchS = round(tapply(d$goals_scored,   group, mean), 2),
    Conceded  = tapply(d$goals_conceded, group, sum),
    PerMatchC = round(tapply(d$goals_conceded, group, mean), 2)
  )
}
goals_table(d$home_away)   # Table 3: Goals by Venue
goals_table(d$band)        # Table 4: Goals by Opponent band

colSums(d[, c("goals_scored", "goals_conceded")])          # 60 scored, 38 conceded
sapply(d[, c("goals_scored", "goals_conceded")], mean)     # 1.30, 0.83
sapply(d[, c("goals_scored", "goals_conceded")], var)      # 1.99, 0.64

# Bottom-band scoring rate without the 8-0 win
with(subset(d, band == "Bottom" & goals_scored != 8), mean(goals_scored))   # 1.30
sum(d$goals_conceded > 1)                                                   # 7 of 46

# ------------------------------------------------------------
# Model building: compare 5 models for each response
# ------------------------------------------------------------
fit_models <- function(resp, data = d) {
  f <- function(rhs) glm(as.formula(paste(resp, "~", rhs)),
                         family = poisson(link = "log"), data = data)
  list(null  = f("1"),
       venue = f("home_away"),
       rank  = f("rank10"),
       main  = f("home_away + rank10"),
       inter = f("home_away * rank10"))
}

compare_models <- function(models) {
  data.frame(
    params = sapply(models, function(m) length(coef(m))),
    AIC    = round(sapply(models, AIC), 1),
    BIC    = round(sapply(models, BIC), 1)
  )
}

ms <- fit_models("goals_scored")
mc <- fit_models("goals_conceded")

compare_models(ms)   # Venue + Rank best: AIC 133.4, BIC 138.9
compare_models(mc)   # Venue + Rank best: AIC 101.8, BIC 107.3

# Likelihood-ratio tests
anova(ms$main, ms$inter, test = "Chisq")   # interaction, goals scored:   p = 0.55
anova(mc$main, mc$inter, test = "Chisq")   # interaction, goals conceded: p = 0.72
drop1(ms$main, test = "Chisq")             # venue LRT 6.80, p = 0.009; rank LRT 8.26, p = 0.004
drop1(mc$main, test = "Chisq")             # venue p = 0.0496; rank p = 0.027

# ------------------------------------------------------------
# Coefficient table (Table 5)
# ------------------------------------------------------------
coef_table <- function(m) {
  s  <- summary(m)$coefficients[-1, ]
  ci <- exp(confint(m))[-1, ]              # profile-likelihood 95% CI
  data.frame(
    log_rate   = round(s[, "Estimate"], 2),
    SE         = round(s[, "Std. Error"], 2),
    rate_ratio = round(exp(s[, "Estimate"]), 2),
    lower      = round(ci[, 1], 2),
    upper      = round(ci[, 2], 2),
    p_wald     = round(s[, "Pr(>|z|)"], 3)
  )
}
coef_table(ms$main)   # Home 2.00 (1.18-3.49), Rank10 1.72 (1.19-2.54)
coef_table(mc$main)   # Home 0.52 (0.26-1.00), Rank10 0.60 (0.37-0.94)

# Per-place rate ratios (5.6% more scored, 5.1% fewer conceded per place)
exp(coef(ms$main)["rank10"] / 10)
exp(coef(mc$main)["rank10"] / 10)

# ------------------------------------------------------------
# Predicted goals per match (Table 6)
# ------------------------------------------------------------
scen <- data.frame(
  scenario  = c("Home vs rank 3 (Strong)", "Away vs rank 3 (Strong)",
                "Home vs Rank 20 (Weak)",  "Away vs Rank 20 (Weak)"),
  home_away = factor(c("Home", "Away", "Home", "Away"), levels = c("Away", "Home")),
  rank10    = c(3, 3, 20, 20) / 10
)

predict_ci <- function(m, newdata) {
  p <- predict(m, newdata, type = "link", se.fit = TRUE)
  round(cbind(fit   = exp(p$fit),
              lower = exp(p$fit - 1.96 * p$se.fit),
              upper = exp(p$fit + 1.96 * p$se.fit)), 2)
}
cbind(scen["scenario"],
      scored   = predict_ci(ms$main, scen),
      conceded = predict_ci(mc$main, scen))

# ------------------------------------------------------------
# Goodness of fit
# ------------------------------------------------------------
gof <- function(m) {
  pearson <- sum(residuals(m, type = "pearson")^2)
  c(deviance      = deviance(m),
    df            = df.residual(m),
    p_deviance    = pchisq(deviance(m), df.residual(m), lower.tail = FALSE),
    pearson_X2    = pearson,
    dispersion    = pearson / df.residual(m),
    p_lower_tail  = pchisq(pearson, df.residual(m)))   # small => under-dispersion
}
round(gof(ms$main), 3)   # dev 49.8 on 43 df, p = 0.22, dispersion 0.99
round(gof(mc$main), 3)   # dev 32.8 on 43 df, dispersion 0.57, lower-tail p = 0.012

# Influence: Cook's distance
cd <- cooks.distance(ms$main)
head(sort(cd, decreasing = TRUE), 3)   # 8-0 win: 0.64; next highest 0.08
d[which.max(cd), ]
4 / nrow(d)                            # guideline 0.087
head(sort(cooks.distance(mc$main), decreasing = TRUE), 3)

# Refit without the 8-0 win
d_no80 <- subset(d, goals_scored != 8)
ms80 <- glm(goals_scored ~ home_away + rank10, family = poisson, data = d_no80)
coef_table(ms80)                  # Home 1.71 (0.98-3.03), Rank10 1.40 (0.94-2.11)
drop1(ms80, test = "Chisq")       # venue p = 0.058, rank p = 0.10
mc80 <- glm(goals_conceded ~ home_away + rank10, family = poisson, data = d_no80)
exp(coef(mc80))                   # barely changes

# Quasi-Poisson check for the under-dispersed goals conceded
mq <- glm(goals_conceded ~ home_away + rank10, family = quasipoisson, data = d)
summary(mq)                       # dispersion 0.575; home p = 0.016, rank p = 0.006

# ------------------------------------------------------------
# Optional figure: fitted goals against opponent rank
# ------------------------------------------------------------
grid <- seq(1, 24, length.out = 100)
par(mfrow = c(1, 2))
for (resp in c("goals_scored", "goals_conceded")) {
  m <- if (resp == "goals_scored") ms$main else mc$main
  plot(d$opponent_rank, d[[resp]], col = ifelse(d$home_away == "Home", "blue", "orange"),
       pch = ifelse(d$home_away == "Home", 16, 15),
       xlab = "Opponent rank (1 = strongest)", ylab = "Goals per match",
       main = ifelse(resp == "goals_scored", "Goals scored", "Goals conceded"))
  for (h in c("Home", "Away")) {
    nd <- data.frame(home_away = factor(h, levels = c("Away", "Home")), rank10 = grid / 10)
    lines(grid, predict(m, nd, type = "response"),
          col = ifelse(h == "Home", "blue", "orange"), lwd = 2, lty = ifelse(h == "Home", 1, 2))
  }
  legend("topleft", c("Home", "Away"), col = c("blue", "orange"), lty = 1:2, lwd = 2, bty = "n")
}
