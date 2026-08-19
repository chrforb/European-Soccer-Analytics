# ============================================================
# H2: Short-term vs Long-term Momentum
# ============================================================

match_clean <- match_clean[
  !is.na(match_clean$home_team_goal) &
    !is.na(match_clean$away_team_goal), ]

# Per-Team Results Table
home_results <- data.frame(
  date          = match_clean$date,
  season        = match_clean$season,
  team_api_id   = match_clean$home_team_api_id,
  goals_for     = match_clean$home_team_goal,
  goals_against = match_clean$away_team_goal
)

away_results <- data.frame(
  date          = match_clean$date,
  season        = match_clean$season,
  team_api_id   = match_clean$away_team_api_id,
  goals_for     = match_clean$away_team_goal,
  goals_against = match_clean$home_team_goal
)

team_results <- rbind(home_results, away_results)

team_results$gd      <- team_results$goals_for - team_results$goals_against
team_results$points  <- ifelse(team_results$gd > 0, 3,
                               ifelse(team_results$gd == 0, 1, 0))
team_results$gd_norm <- (pmin(pmax(team_results$gd, -5), 5) + 5) / 10
team_results$composite <- (team_results$points / 3) * 0.6 +
  team_results$gd_norm      * 0.4

team_results <- team_results[order(team_results$team_api_id, team_results$date), ]

# WMA Functions
calc_wma_short <- function(x) {
  n <- length(x)
  m <- rep(NA, n)
  if (n >= 6)
    for (i in 6:n)
      m[i] <- (x[i-1]*5 + x[i-2]*4 + x[i-3]*3 + x[i-4]*2 + x[i-5]*1) / 15
  return(m)
}

calc_wma_long <- function(x) {
  n <- length(x)
  m <- rep(NA, n)
  if (n >= 21)
    for (i in 21:n) {
      weights <- 20:1
      m[i] <- sum(x[(i-20):(i-1)] * weights) / sum(weights)
    }
  return(m)
}

team_results$momentum_short <- ave(team_results$composite,
                                   team_results$team_api_id,
                                   FUN = calc_wma_short)
team_results$momentum_long  <- ave(team_results$composite,
                                   team_results$team_api_id,
                                   FUN = calc_wma_long)

# Tactical Attributes
team_attr_sorted  <- team_attr_clean[order(team_attr_clean$team_api_id,
                                           team_attr_clean$date), ]
team_attr_latest  <- team_attr_sorted[
  !duplicated(team_attr_sorted$team_api_id, fromLast = TRUE), ]
team_tactical     <- team_attr_latest[, c("team_api_id", "buildUpPlaySpeed",
                                          "chanceCreationShooting", "defencePressure")]

# Join Momentum to Match Table
home_short <- team_results[, c("date", "team_api_id", "momentum_short")]
away_short <- team_results[, c("date", "team_api_id", "momentum_short")]
home_long  <- team_results[, c("date", "team_api_id", "momentum_long")]
away_long  <- team_results[, c("date", "team_api_id", "momentum_long")]

names(home_short) <- c("date", "home_team_api_id", "home_momentum_short")
names(away_short) <- c("date", "away_team_api_id", "away_momentum_short")
names(home_long)  <- c("date", "home_team_api_id", "home_momentum_long")
names(away_long)  <- c("date", "away_team_api_id", "away_momentum_long")

match_h2 <- merge(match_clean, home_short, by = c("date", "home_team_api_id"))
match_h2 <- merge(match_h2,   away_short, by = c("date", "away_team_api_id"))
match_h2 <- merge(match_h2,   home_long,  by = c("date", "home_team_api_id"))
match_h2 <- merge(match_h2,   away_long,  by = c("date", "away_team_api_id"))
match_h2 <- merge(match_h2,   team_tactical,
                  by.x = "home_team_api_id", by.y = "team_api_id", all.x = TRUE)

# Feature Engineering
match_h2$momentum_short_diff <- match_h2$home_momentum_short - match_h2$away_momentum_short
match_h2$momentum_long_diff  <- match_h2$home_momentum_long  - match_h2$away_momentum_long
match_h2$actual_gd           <- match_h2$home_team_goal - match_h2$away_team_goal

match_h2$win <- ifelse(
  match_h2$momentum_short_diff > 0 & match_h2$actual_gd > 0, 1L,
  ifelse(
    match_h2$momentum_short_diff < 0 & match_h2$actual_gd < 0, 1L,
    ifelse(match_h2$actual_gd == 0, NA_integer_, 0L)
  )
)

match_h2$implied_prob <- 1 / match_h2$B365H

match_h2 <- match_h2[
  !is.na(match_h2$win) &
    !is.na(match_h2$momentum_short_diff) &
    !is.na(match_h2$momentum_long_diff), ]

cat("Final rows (draws excluded):", nrow(match_h2), "\n")
print(table(match_h2$win))

# ============================================================
# Models
# ============================================================

# Quadratic (shows why it fails)
model_quad <- lm(actual_gd ~ momentum_short_diff + I(momentum_short_diff^2),
                 data = match_h2)
cat("Quadratic R²:", round(summary(model_quad)$r.squared, 4), "\n")

# Logistic Models
model_logit_short <- glm(win ~ momentum_short_diff,
                         data = match_h2, family = binomial)
model_logit_long  <- glm(win ~ momentum_long_diff,
                         data = match_h2, family = binomial)
model_combined    <- glm(win ~ momentum_short_diff + momentum_long_diff,
                         data = match_h2, family = binomial)
model_tactical    <- glm(win ~ momentum_short_diff + momentum_long_diff +
                           buildUpPlaySpeed + chanceCreationShooting + defencePressure,
                         data = match_h2, family = binomial)

print(summary(model_logit_short))
print(summary(model_logit_long))
print(summary(model_combined))
print(summary(model_tactical))

# AIC Comparison
cat("Short-term AIC:", round(AIC(model_logit_short), 2), "\n")
cat("Long-term AIC: ", round(AIC(model_logit_long),  2), "\n")
cat("Combined AIC:  ", round(AIC(model_combined),    2), "\n")
cat("Tactical AIC:  ", round(AIC(model_tactical),    2), "\n")

# Standardised Coefficients
match_h2_scaled <- match_h2
match_h2_scaled$momentum_short_diff <- scale(match_h2$momentum_short_diff)
match_h2_scaled$momentum_long_diff  <- scale(match_h2$momentum_long_diff)

model_std  <- glm(win ~ momentum_short_diff + momentum_long_diff,
                  data = match_h2_scaled, family = binomial)
coef_short <- coef(model_std)["momentum_short_diff"]
coef_long  <- coef(model_std)["momentum_long_diff"]
print(coef(model_std))

# Betting Benchmark
match_bench <- match_h2[!is.na(match_h2$implied_prob), ]
model_acc   <- mean((predict(model_combined, newdata = match_bench,
                             type = "response") > 0.5) == match_bench$win)
betting_acc <- mean((match_bench$implied_prob > 0.5) == match_bench$win)

cat(sprintf("Model accuracy:        %.1f%%\n", model_acc   * 100))
cat(sprintf("Betting odds accuracy: %.1f%%\n", betting_acc * 100))

# ============================================================
# Visualizations
# ============================================================

make_bins <- function(diff_col, win_col, by = 0.05) {
  brks   <- seq(floor(min(diff_col, na.rm = TRUE) / by) * by,
                ceiling(max(diff_col, na.rm = TRUE) / by) * by, by = by)
  bins   <- cut(diff_col, breaks = brks)
  agg    <- aggregate(win_col ~ bins, FUN = mean)
  agg    <- agg[order(agg$bins), ]
  mids   <- tapply(diff_col, bins, mean, na.rm = TRUE)
  common <- intersect(names(mids), as.character(agg$bins))
  list(agg = agg[as.character(agg$bins) %in% common, ], mids = mids[common])
}

bs <- make_bins(match_h2$momentum_short_diff, match_h2$win)
bl <- make_bins(match_h2$momentum_long_diff,  match_h2$win)

x_seq          <- seq(-0.8, 0.8, length.out = 300)
prob_short_crv <- 1 / (1 + exp(-(coef(model_logit_short)[1] +
                                   coef(model_logit_short)[2] * x_seq)))
prob_long_crv  <- 1 / (1 + exp(-(coef(model_logit_long)[1]  +
                                   coef(model_logit_long)[2]  * x_seq)))

x_range <- seq(min(match_h2$momentum_short_diff),
               max(match_h2$momentum_short_diff), length.out = 200)
y_quad  <- predict(model_quad, newdata = data.frame(momentum_short_diff = x_range))

# Graph 1: Quadratic — why it fails
plot(jitter(match_h2$momentum_short_diff, factor = 1),
     jitter(match_h2$actual_gd, factor = 0.4),
     col  = rgb(0.2, 0.5, 0.8, 0.07), pch = 20,
     main = "Graph 1: Quadratic Regression — Why It Fails for H2\n(nearly flat curve, R² ≈ 0)",
     xlab = "Short-term Momentum Differential",
     ylab = "Actual Goal Differential")
lines(x_range, y_quad, col = "red", lwd = 2.5)
abline(h = 0, col = "gray60", lty = 3)
legend("topleft",
       legend = c("Quadratic fit (nearly flat)",
                  sprintf("R² = %.4f", summary(model_quad)$r.squared)),
       col = c("red", NA), lty = c(1, NA), lwd = c(2.5, NA), bty = "n", cex = 0.85)

# Graph 2: Win Rate by Short-term Bin
step2 <- max(1, floor(nrow(bs$agg) / 8))
bp2   <- barplot(bs$agg[, 2], col = "#378ADD",
                 main = "Graph 2: Higher-Momentum Team Win Rate\nby Short-term Momentum Bin",
                 ylab = "Win Rate (higher-momentum team)",
                 xlab = "Short-term Momentum Differential",
                 ylim = c(0, 1), names.arg = rep("", nrow(bs$agg)))
axis(1, at     = bp2[seq(1, length(bp2), by = step2)],
     labels = as.character(bs$agg$bins)[seq(1, nrow(bs$agg), by = step2)],
     las = 2, cex.axis = 0.6)
abline(h = 0.5, col = "red", lty = 2, lwd = 1.5)
legend("topleft", legend = "50% baseline", col = "red", lty = 2, bty = "n", cex = 0.8)

# Graph 3: Logistic Curves + Observed Win Rates

par(mar = c(5, 4, 4, 12), xpd = TRUE)
plot(x_seq, prob_short_crv, type = "n", ylim = c(0, 1),
     main = "Graph 3: P(Higher-Momentum Team Wins)\nLogistic Curves vs Observed Win Rate",
     xlab = "Composite Momentum Differential",
     ylab = "P(Higher-Momentum Team Wins)")
points(bs$mids, bs$agg[, 2], col = rgb(0.2, 0.5, 0.8, 0.8), pch = 16, cex = 1.2)
points(bl$mids, bl$agg[, 2], col = rgb(0.1, 0.6, 0.4, 0.8), pch = 17, cex = 1.2)
lines(x_seq, prob_short_crv, col = "#378ADD", lwd = 2.5)
lines(x_seq, prob_long_crv,  col = "#1D9E75", lwd = 2.5, lty = 2)
abline(h = 0.5, col = "gray60", lty = 3)
text(x = par("usr")[2] * 0.95, y = 0.08,
     labels = sprintf("Model accuracy: %.1f%%\nBetting benchmark: %.1f%%",
                      model_acc * 100, betting_acc * 100),
     adj = 1, cex = 0.82, col = "gray30")
legend(x = par("usr")[2] * 1.02, y = par("usr")[4],
       legend = c("Short-term logistic", "Long-term logistic",
                  "Observed (short)", "Observed (long)"),
       col = c("#378ADD", "#1D9E75",
               rgb(0.2, 0.5, 0.8, 0.8), rgb(0.1, 0.6, 0.4, 0.8)),
       lty = c(1, 2, NA, NA), pch = c(NA, NA, 16, 17),
       lwd = c(2.5, 2.5, NA, NA), bty = "n", cex = 0.78)
par(mar = c(5, 4, 4, 2), xpd = FALSE)

# Graph 4: Standardised Coefficients — H2 Verdict
coef_vals  <- c(abs(coef_short), abs(coef_long))
coef_names <- c("Short-term\n(5-match WMA)", "Long-term\n(20-match WMA)")
bp4 <- barplot(coef_vals, names.arg = coef_names,
               col  = c("#378ADD", "#1D9E75"),
               main = "Graph 4: Standardised Coefficients\n(higher = stronger predictor)",
               ylab = "Absolute Standardised Coefficient",
               ylim = c(0, max(coef_vals) * 1.35))
text(bp4, coef_vals + max(coef_vals) * 0.05,
     labels = round(coef_vals, 4), cex = 0.95, font = 2)
verdict     <- ifelse(abs(coef_short) > abs(coef_long), "H2 SUPPORTED", "H2 NOT SUPPORTED")
verdict_col <- ifelse(abs(coef_short) > abs(coef_long), "#185FA5", "#A32D2D")
mtext(verdict, side = 3, line = 0.2, cex = 1.1, col = verdict_col, font = 2)

# ============================================================
# Final Summary
# ============================================================
cat("\n============================================================\n")
cat("H2 FINAL SUMMARY\n")
cat("============================================================\n")
cat(sprintf("Quadratic R²:          %.4f\n", summary(model_quad)$r.squared))
cat(sprintf("Std. Coef (Short):     %.4f\n", coef_short))
cat(sprintf("Std. Coef (Long):      %.4f\n", coef_long))
cat(sprintf("Model accuracy:        %.1f%%\n", model_acc   * 100))
cat(sprintf("Betting accuracy:      %.1f%%\n", betting_acc * 100))
if (abs(coef_short) > abs(coef_long)) {
  cat("RESULT: H2 SUPPORTED — short-term momentum is the stronger predictor.\n")
} else {
  cat("RESULT: H2 NOT SUPPORTED — long-term momentum is the stronger predictor.\n")
}
cat("============================================================\n")