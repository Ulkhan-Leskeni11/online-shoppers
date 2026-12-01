# PART 2: DATA PREPARATION AND EDA

# Run from the folder containing online_shoppers_intention.csv.
dir.create("EDA_Output", showWarnings = FALSE)
dir.create("Prior_Output", showWarnings = FALSE)

data_org <- read.csv("online_shoppers_intention.csv")
#Choose 4k rows
set.seed(1)
data <- data_org[sample(nrow(data_org), 4000), ]
cat("Sample size:", nrow(data), "\n")

#Fixing data types
month_map <- c(
  "Jan" = 1, "Feb" = 2, "Mar" = 3, "Apr" = 4,
  "May" = 5, "June" = 6, "Jun" = 6, "Jul" = 7,
  "Aug" = 8, "Sep" = 9, "Oct" = 10, "Nov" = 11, "Dec" = 12
)
data$Month <- month_map[data$Month]

data$Weekend <- as.integer(data$Weekend)
data$Revenue <- as.integer(data$Revenue)

# Missing values check
print(colSums(is.na(data)))
stopifnot(!anyNA(data), all(data$Revenue %in% c(0, 1)))

# Duplicate rows check
cat("Identical rows:", sum(duplicated(data)), "\n")

print(
  "Identical rows were retained because the dataset
   does not contain unique session identifiers.
   Therefore, we cannot confirm whether identical
   observations represent duplicate sessions."
)

# -BASIC DISTRIBUTIONS-----------------------------------
# FIRST 9 COLUMNS

pdf(file.path("EDA_Output", "eda_figures.pdf"), width = 11, height = 8.5)
par(mfrow = c(3, 3), mar = c(4, 3, 2, 1))

for (col_name in names(data)[1:9]) {
  hist(data[[col_name]],
       main = col_name,
       col = "skyblue",
       xlab = "",
       ylab = "",
       border = "white")
}

# LAST 9 COLUMNS

par(mfrow = c(3, 3), mar = c(4, 3, 2, 1))

for (col_name in names(data)[10:18]) {

  if (is.numeric(data[[col_name]])) {
    hist(data[[col_name]],
         main = col_name,
         col = "skyblue",
         xlab = "", ylab = "", border = "white")
  } else {
    barplot(table(data[[col_name]]),
            main = col_name,
            col = "skyblue",
            border = "white")
  }

}

par(mfrow = c(1, 1))

print(table(data$Revenue))
print(table(data$VisitorType))

# Frequency and percentage tables: Rows = VisitorType, Columns = Revenue
print(table(VisitorType = data$VisitorType, Revenue = data$Revenue))
print(round(prop.table(table(data$VisitorType, data$Revenue), margin = 1) * 100, 2))

# 1. REVENUE BREAKDOWN BY VISITORTYPE

counts <- table(data$Revenue, data$VisitorType)
pcts   <- round(prop.table(counts, margin = 2) * 100, 1)

bp <- barplot(
  counts,
  beside = TRUE,
  col = c("tomato", "lightgreen"),
  legend.text = c("No Purchase", "Purchase"),
  args.legend = list(x = "topleft", bty = "n"),
  main = "Revenue Breakdown by Visitor Type",
  ylim = c(0, max(counts) * 1.25)
)

text(bp, counts + 80, paste0(pcts, "%"), font = 2)

# 1. STRONG CORRELATIONS HEATMAP(|r|=>0.1)
# Select numerical variables for correlation analysis
numeric_cols <- c(
  "Administrative",
  "Administrative_Duration",
  "Informational",
  "Informational_Duration",
  "ProductRelated",
  "ProductRelated_Duration",
  "BounceRates",
  "ExitRates",
  "PageValues",
  "SpecialDay",
  "Revenue"
)

cor_mat <- cor(data[numeric_cols])
cols    <- names(which(abs(cor_mat["Revenue", ]) >= 0.1))
sub_cor <- cor_mat[cols, cols]
n       <- length(cols)

par(mar = c(7, 7, 3, 1))
image(1:n, 1:n, t(sub_cor)[, n:1],
      col = hcl.colors(100, "Blue-Red 3"),
      axes = FALSE, xlab = "", ylab = "",
      main = "Features Correlation to Revenue (|r| >= 0.1)")

axis(1, 1:n, cols, las = 2)
axis(2, 1:n, rev(cols), las = 2)

for (i in 1:n) {
  for (j in 1:n) {
    txt <- sprintf("%.2f", sub_cor[i, j])
    txt <- gsub("0\\.", ".", txt)
    text(j, n - i + 1, txt, font = 2)
  }
}

par(mar = c(5, 4, 4, 2) + 0.1)

# BAYESIAN MODEL INPUT TABLE

# Keep only New and Returning visitors
comparison_data <- subset(
  data,
  VisitorType %in% c("New_Visitor", "Returning_Visitor")
)

# Calculate Binomial counts
conversion_stats_raw <- aggregate(
  Revenue ~ VisitorType,
  data = comparison_data,
  FUN = function(x) c(
    Sessions = length(x),
    Purchases = sum(x),
    ConversionRate = mean(x)
  )
)

# Create a clean table
conversion_stats <- data.frame(
  VisitorType = conversion_stats_raw$VisitorType,
  Sessions = conversion_stats_raw$Revenue[, "Sessions"],
  Purchases = conversion_stats_raw$Revenue[, "Purchases"],
  ConversionRate = conversion_stats_raw$Revenue[, "ConversionRate"]
)

# Display table
print(conversion_stats)

# Save table as CSV
write.csv(
  conversion_stats,
  "visitor_conversion_statistics.csv",
  row.names = FALSE
)

# CONVERSION RATE COMPARISON

conversion_rates <- setNames(
  conversion_stats$ConversionRate * 100,
  conversion_stats$VisitorType
)

bp <- barplot(
  conversion_rates,
  main = "Purchase Conversion Rate by Visitor Type",
  xlab = "Visitor Type",
  ylab = "Conversion Rate (%)",
  col = c("skyblue", "lightgreen"),
  ylim = c(0, max(conversion_rates) * 1.2)
)

text(
  x = bp,
  y = conversion_rates,
  labels = paste0(round(conversion_rates, 2), "%"),
  pos = 3
)

# EXPORT PREPARED DATASET

write.csv(
  data,
  "online_shoppers_prepared.csv",
  row.names = FALSE
)

# ADDITIONAL EDA SUMMARY TABLES

# Revenue distribution
revenue_stats <- as.data.frame(
  table(data$Revenue)
)

names(revenue_stats) <- c("Revenue", "Count")

revenue_stats$Percentage <- round(
  revenue_stats$Count / sum(revenue_stats$Count) * 100,
  2
)

write.csv(
  revenue_stats,
  "revenue_distribution.csv",
  row.names = FALSE
)

# Visitor type distribution
visitor_stats <- as.data.frame(
  table(data$VisitorType)
)

names(visitor_stats) <- c("VisitorType", "Count")

visitor_stats$Percentage <- round(
  visitor_stats$Count / sum(visitor_stats$Count) * 100,
  2
)

write.csv(
  visitor_stats,
  "visitor_type_distribution.csv",
  row.names = FALSE
)

# Descriptive statistics
numeric_vars <- c(
  "Administrative",
  "Administrative_Duration",
  "Informational",
  "Informational_Duration",
  "ProductRelated",
  "ProductRelated_Duration",
  "BounceRates",
  "ExitRates",
  "PageValues",
  "SpecialDay"
)

descriptive_stats <- data.frame(
  Variable = numeric_vars,
  Mean = sapply(data[numeric_vars], mean),
  Median = sapply(data[numeric_vars], median),
  SD = sapply(data[numeric_vars], sd),
  Min = sapply(data[numeric_vars], min),
  Max = sapply(data[numeric_vars], max),
  row.names = NULL
)

write.csv(
  descriptive_stats,
  "descriptive_statistics.csv",
  row.names = FALSE
)

dev.off()

# PART 3: PRIOR AND LIKELIHOOD

stats <- conversion_stats

# Check required columns
required <- c("VisitorType", "Sessions", "Purchases")

if (!all(required %in% names(stats))) {
  stop("Required columns are missing.")
}

# Select only New and Returning Visitors
labels <- c("New_Visitor", "Returning_Visitor")

if (!all(labels %in% stats$VisitorType)) {
  stop("One or both visitor groups are missing.")
}

if (anyDuplicated(stats$VisitorType)) {
  stop("Expected one row per visitor type.")
}

comparison <- stats[
  match(labels, stats$VisitorType),
  ,
  drop = FALSE
]

if (anyNA(comparison[, required])) {
  stop("Missing values in model input.")
}

if (any(
  comparison$Sessions <= 0 |
  comparison$Purchases < 0 |
  comparison$Purchases > comparison$Sessions
)) {
  stop("Invalid binomial counts.")
}

if (any(
  comparison$Sessions != floor(comparison$Sessions) |
  comparison$Purchases != floor(comparison$Purchases)
)) {
  stop("Sessions and Purchases must be integers.")
}

# 2. DEFINE MODEL PARAMETERS

# New Visitors
n_N <- comparison$Sessions[1]
y_N <- comparison$Purchases[1]

# Returning Visitors
n_R <- comparison$Sessions[2]
y_R <- comparison$Purchases[2]

# Observed conversion rates
rate_N <- y_N / n_N
rate_R <- y_R / n_R

cat("New Visitors:", y_N, "/", n_N,
    "=", round(rate_N, 4), "\n")

cat("Returning Visitors:", y_R, "/", n_R,
    "=", round(rate_R, 4), "\n")

# 3. DEFINE BETA PRIORS

# Independent Beta(1,1) priors
alpha_N <- 1
beta_N <- 1

alpha_R <- 1
beta_R <- 1

# Grid of possible purchase probabilities
theta <- seq(0.001, 0.999, length.out = 2000)

# Calculate prior densities
prior_N <- dbeta(theta, alpha_N, beta_N)
prior_R <- dbeta(theta, alpha_R, beta_R)

# 4. FIGURE 1: MAIN PRIOR DISTRIBUTIONS

pdf(file.path("Prior_Output", "prior_likelihood_figures.pdf"), width = 9, height = 6)
plot(
  theta, prior_N,
  type = "l",
  col = "blue",
  lwd = 2,
  ylim = c(0, 1.5),
  xlab = "Purchase Probability (theta)",
  ylab = "Prior Density",
  main = "Beta(1,1) Prior Distributions"
)

# Both priors overlap because they are identical
lines(
  theta, prior_R,
  col = "red",
  lwd = 2,
  lty = 2
)

legend(
  "topright",
  legend = c(
    "New Visitors (solid)",
    "Returning Visitors (dashed)"
  ),
  col = c("blue", "red"),
  lty = c(1, 2),
  lwd = 2,
  bty = "n"
)

# 5. BINOMIAL LIKELIHOOD

# New Visitors:
# Y_N | theta_N ~ Binomial(n_N, theta_N)

# Returning Visitors:
# Y_R | theta_R ~ Binomial(n_R, theta_R)

# Calculate log-likelihoods
loglik_N <- dbinom(
  y_N,
  size = n_N,
  prob = theta,
  log = TRUE
)

loglik_R <- dbinom(
  y_R,
  size = n_R,
  prob = theta,
  log = TRUE
)

# Normalize each likelihood to maximum 1
# to avoid numerical underflow
lik_N <- exp(loglik_N - max(loglik_N))
lik_R <- exp(loglik_R - max(loglik_R))

# 6. FIGURE 2: LIKELIHOOD COMPARISON

plot(
  theta, lik_N,
  type = "l",
  col = "blue",
  lwd = 2,
  ylim = c(0, 1.05),
  xlab = "Purchase Probability (theta)",
  ylab = "Relative Likelihood",
  main = "Binomial Likelihood Comparison"
)

lines(
  theta, lik_R,
  col = "red",
  lwd = 2
)

# Vertical lines at observed conversion rates
abline(
  v = c(rate_N, rate_R),
  col = c("blue", "red"),
  lty = 3
)

legend(
  "topright",
  legend = c(
    sprintf("New Visitors: %.2f%%", rate_N * 100),
    sprintf("Returning Visitors: %.2f%%", rate_R * 100)
  ),
  col = c("blue", "red"),
  lwd = 2,
  bty = "n"
)

# 7. FIGURE 3: COMPARISON OF BETA PRIORS

# Illustrative alternative priors

prior_uniform <- dbeta(theta, 1, 1)
prior_weak <- dbeta(theta, 2, 2)
prior_concentrated <- dbeta(theta, 10, 10)

plot(
  theta, prior_uniform,
  type = "l",
  col = "black",
  lwd = 2,
  ylim = c(0, 4),
  xlab = "Purchase Probability (theta)",
  ylab = "Prior Density",
  main = "Comparison of Beta Prior Distributions"
)

lines(
  theta, prior_weak,
  col = "blue",
  lwd = 2
)

lines(
  theta, prior_concentrated,
  col = "red",
  lwd = 2
)

legend(
  "topright",
  legend = c(
    "Beta(1,1) - Uniform",
    "Beta(2,2) - Weakly Concentrated",
    "Beta(10,10) - More Concentrated"
  ),
  col = c("black", "blue", "red"),
  lwd = 2,
  bty = "n"
)

# 8. EXPORT MODEL INPUT FOR PERSON 4

dev.off()

model_input <- data.frame(
  VisitorType = labels,
  Sessions = c(n_N, n_R),
  Purchases = c(y_N, y_R),
  PriorAlpha = c(alpha_N, alpha_R),
  PriorBeta = c(beta_N, beta_R)
)

print(model_input)

write.csv(
  model_input,
  "model_input.csv",
  row.names = FALSE
)

# PART 4: POSTERIOR ANALYSIS

# POSTERIOR ANALYSIS + RESULTS
# Project: Online Shoppers Purchasing Intention (UCI)
# Input: model_input.csv (session counts and Beta prior parameters).
# All calculations use base R (no extra packages required).

stats <- model_input
required <- c("VisitorType", "Sessions", "Purchases", "PriorAlpha", "PriorBeta")
stopifnot(all(required %in% names(stats)))
labels <- c("New_Visitor", "Returning_Visitor")
stopifnot(all(labels %in% stats$VisitorType), !anyDuplicated(stats$VisitorType))
stats <- stats[match(labels, stats$VisitorType), , drop = FALSE]
stopifnot(!anyNA(stats[,required]), all(stats$Sessions > 0),
          all(stats$Purchases >= 0), all(stats$Purchases <= stats$Sessions),
          all(stats$PriorAlpha > 0), all(stats$PriorBeta > 0))

# Beta-Binomial conjugate update:
# Posterior = Beta(prior alpha + purchases, prior beta + non-purchases)
stats$PosteriorAlpha <- stats$PriorAlpha + stats$Purchases
stats$PosteriorBeta  <- stats$PriorBeta + stats$Sessions - stats$Purchases
stats$ObservedRate   <- stats$Purchases / stats$Sessions
stats$PosteriorMean  <- stats$PosteriorAlpha / (stats$PosteriorAlpha + stats$PosteriorBeta)
stats$CI_Lower <- qbeta(0.025, stats$PosteriorAlpha, stats$PosteriorBeta)
stats$CI_Upper <- qbeta(0.975, stats$PosteriorAlpha, stats$PosteriorBeta)

# Explicit group parameters
n <- stats[stats$VisitorType == "New_Visitor", ]
r <- stats[stats$VisitorType == "Returning_Visitor", ]

# Accurate P(theta_R > theta_N | Data) via numerical integration.
# Integral f_R(x) * F_N(x) dx, with independent posterior distributions.
p_returning_higher <- integrate(
  function(x) dbeta(x, r$PosteriorAlpha, r$PosteriorBeta) *
    pbeta(x, n$PosteriorAlpha, n$PosteriorBeta),
  lower = 0, upper = 1, rel.tol = 1e-12, abs.tol = 1e-14
)$value
p_new_higher <- 1 - p_returning_higher

cat("=== POSTERIOR RESULTS ===\n")
print(stats[, c("VisitorType", "Sessions", "Purchases", "PosteriorAlpha",
                "PosteriorBeta", "PosteriorMean", "CI_Lower", "CI_Upper")], row.names = FALSE)
cat(sprintf("\nP(theta_R > theta_N | Data) = %.12g\n", p_returning_higher))
cat(sprintf("P(theta_N > theta_R | Data) = %.12g\n", p_new_higher))
cat(sprintf("Posterior mean difference (N - R) = %.4f percentage points\n",
            100 * (n$PosteriorMean - r$PosteriorMean)))

out_dir <- "Posterior_Output"
dir.create(out_dir, showWarnings = FALSE)
write.csv(stats, file.path(out_dir, "posterior_summary.csv"), row.names = FALSE)
write.csv(data.frame(
  Statistic = c("P(Returning > New)", "P(New > Returning)", "Posterior mean difference (New - Returning), percentage points"),
  Value = c(p_returning_higher, p_new_higher, 100 * (n$PosteriorMean - r$PosteriorMean))
), file.path(out_dir, "posterior_comparison.csv"), row.names = FALSE)

# FIGURE 1: Posterior densities
x <- seq(0.07, 0.36, length.out = 1600)
d_n <- dbeta(x, n$PosteriorAlpha, n$PosteriorBeta)
d_r <- dbeta(x, r$PosteriorAlpha, r$PosteriorBeta)
png(file.path(out_dir, "01_posterior_distributions.png"), width = 1500, height = 900, res = 160)
plot(100*x, d_n, type = "l", col = "#1673B1", lwd = 3,
     xlab = "Purchase probability (%)", ylab = "Density (probability scale)",
     main = "Posterior Purchase Probabilities: New vs Returning",
     ylim = c(0, max(d_n, d_r)*1.15))
lines(100*x, d_r, col = "#D2682C", lwd = 3)
abline(v = c(100*n$PosteriorMean, 100*r$PosteriorMean),
       col = c("#1673B1", "#D2682C"), lty = 2, lwd = 2)
legend("topright", legend = c("New Visitors", "Returning Visitors", "Dashed = posterior means"),
       col = c("#1673B1", "#D2682C", "gray40"), lwd = c(3,3,2),
       lty = c(1,1,2), bty = "n")
dev.off()

# FIGURE 2: Posterior means with 95% credible intervals
png(file.path(out_dir, "02_credible_intervals.png"), width = 1500, height = 900, res = 160)
par(mar = c(5, 9, 4, 3))
ypos <- c(2,1)
plot(100*stats$PosteriorMean, ypos, xlim = c(0, 35), ylim = c(0.5, 2.5),
     pch = 19, cex = 2, col = c("#1673B1", "#D2682C"),
     yaxt = "n", ylab = "", xlab = "Purchase probability (%)",
     main = "Posterior Means and 95% Credible Intervals")
axis(2, at = ypos, labels = c("New Visitors", "Returning Visitors"), las = 1)
segments(100*stats$CI_Lower, ypos, 100*stats$CI_Upper, ypos,
         col = c("#1673B1", "#D2682C"), lwd = 4)
segments(100*stats$CI_Lower, ypos-0.10, 100*stats$CI_Lower, ypos+0.10,
         col = c("#1673B1", "#D2682C"), lwd = 2)
segments(100*stats$CI_Upper, ypos-0.10, 100*stats$CI_Upper, ypos+0.10,
         col = c("#1673B1", "#D2682C"), lwd = 2)
text(100*stats$CI_Upper+1, ypos, labels = sprintf("%.2f%%", 100*stats$PosteriorMean), pos = 4)
dev.off()

# FIGURE 3: Posterior probability of comparison, shown as a takeaway panel
png(file.path(out_dir, "03_probability_comparison.png"), width = 1500, height = 900, res = 160)
par(mar = c(2,2,3,2))
plot.new(); plot.window(xlim=c(0,1),ylim=c(0,1))
title("Posterior Comparison of Purchase Probabilities", cex.main = 1.45)
text(.5,.70,"P(New > Returning | Data)",cex=1.6)
text(.5,.58,sprintf("%.9f%%",100*p_new_higher),cex=2.2,col="#1673B1",font=2)
text(.5,.37,"P(Returning > New | Data)",cex=1.45)
text(.5,.25,sprintf("%.3e",p_returning_higher),cex=2,col="#D2682C",font=2)
text(.5,.12,"Posterior probabilities are conditional on the model and sampled data.",cex=1)
dev.off()
cat("\nSaved tables and charts in Posterior_Output/\n")

# PART 5: SENSITIVITY ANALYSIS AND PPC

out_dir <- "Part5_Output"
dir.create(out_dir, showWarnings = FALSE)

# ---------- 2. THE PRIORS TO COMPARE ----------
priors <- data.frame(
  Prior = c("Beta(1,1)", "Beta(2,2)", "Beta(10,10)"),
  a     = c(1, 2, 10),
  b     = c(1, 2, 10)
)

# ---------- 3. POSTERIOR FOR EACH PRIOR ----------
set.seed(207)
S <- 100000   # number of draws for the difference interval
table_rows <- list()

for (i in 1:nrow(priors)) {
  a <- priors$a[i]
  b <- priors$b[i]

  # Beta-Binomial update: Beta(a + y, b + n - y)
  aN <- a + y_N;  bN <- b + n_N - y_N
  aR <- a + y_R;  bR <- b + n_R - y_R

  # P(theta_R > theta_N | Data): integral of f_R(x) * F_N(x) dx
  p_R_higher <- integrate(
    function(x) dbeta(x, aR, bR) * pbeta(x, aN, bN),
    lower = 0, upper = 1, rel.tol = 1e-12, abs.tol = 1e-14
  )$value

  # Difference theta_N - theta_R from posterior draws
  diff_draws <- rbeta(S, aN, bN) - rbeta(S, aR, bR)

  table_rows[[i]] <- data.frame(
    Prior            = priors$Prior[i],
    Mean_New_pct     = round(100 * aN / (aN + bN), 2),
    CI_New_low_pct   = round(100 * qbeta(0.025, aN, bN), 2),
    CI_New_high_pct  = round(100 * qbeta(0.975, aN, bN), 2),
    Mean_Ret_pct     = round(100 * aR / (aR + bR), 2),
    CI_Ret_low_pct   = round(100 * qbeta(0.025, aR, bR), 2),
    CI_Ret_high_pct  = round(100 * qbeta(0.975, aR, bR), 2),
    P_Ret_greater_New = p_R_higher,
    Diff_New_minus_Ret_mean_pp = round(100 * mean(diff_draws), 2),
    Diff_low_pp      = round(100 * quantile(diff_draws, 0.025), 2),
    Diff_high_pp     = round(100 * quantile(diff_draws, 0.975), 2),
    row.names = NULL
  )
}

sens_table <- do.call(rbind, table_rows)
print(sens_table, row.names = FALSE)
write.csv(sens_table, file.path(out_dir, "prior_sensitivity_table.csv"), row.names = FALSE)

all_same_side <- all(sens_table$P_Ret_greater_New < 0.5) |
  all(sens_table$P_Ret_greater_New > 0.5)
if (all_same_side) {
  cat("\nRESULT: the conclusion does NOT change across priors.\n")
} else {
  cat("\nRESULT: the conclusion CHANGES across priors. Report this.\n")
}

# ---------- 4. FIGURE 1: POSTERIOR DENSITIES FOR 3 PRIORS ----------
x <- seq(0.08, 0.36, length.out = 1600)
cols <- c("black", "blue", "red")

png(file.path(out_dir, "01_prior_sensitivity.png"), width = 1500, height = 900, res = 160)
par(mfrow = c(1, 2), mar = c(5, 4, 4, 1))

# Left panel: New visitors
plot(NULL, xlim = c(100 * min(x), 100 * max(x)), ylim = c(0, 25),
     xlab = "Purchase probability (%)", ylab = "Density (probability scale)",
     main = "New Visitors")
for (i in 1:nrow(priors)) {
  lines(100 * x, dbeta(x, priors$a[i] + y_N, priors$b[i] + n_N - y_N),
        col = cols[i], lwd = 2, lty = i)
}
legend("topright", legend = priors$Prior, col = cols, lwd = 2, lty = 1:3, bty = "n")

# Right panel: Returning visitors
plot(NULL, xlim = c(100 * min(x), 100 * max(x)), ylim = c(0, 1.15 * max(sapply(seq_len(nrow(priors)), function(i)
       max(dbeta(x, priors$a[i] + y_R, priors$b[i] + n_R - y_R))))),
     xlab = "Purchase probability (%)", ylab = "Density (probability scale)",
     main = "Returning Visitors")
for (i in 1:nrow(priors)) {
  lines(100 * x, dbeta(x, priors$a[i] + y_R, priors$b[i] + n_R - y_R),
        col = cols[i], lwd = 2, lty = i)
}
legend("topright", legend = priors$Prior, col = cols, lwd = 2, lty = 1:3, bty = "n")
dev.off()

# ---------- 5. POSTERIOR PREDICTIVE CHECK (prior Beta(1,1)) ----------
set.seed(207)
S_ppc <- 4000

ppc_one_group <- function(y_obs, n, a_post, b_post) {
  theta_draws <- rbeta(S_ppc, a_post, b_post)    # draw theta from posterior
  y_rep       <- rbinom(S_ppc, size = n, prob = theta_draws)  # simulate new data
  list(
    y_rep = y_rep,
    low   = quantile(y_rep, 0.025),
    high  = quantile(y_rep, 0.975),
    p_val = mean(y_rep >= y_obs)
  )
}

ppc_N <- ppc_one_group(y_N, n_N, 1 + y_N, 1 + n_N - y_N)
ppc_R <- ppc_one_group(y_R, n_R, 1 + y_R, 1 + n_R - y_R)

ppc_table <- data.frame(
  Group        = c("New", "Returning"),
  Observed     = c(y_N, y_R),
  Sim_2.5pct   = c(ppc_N$low,  ppc_R$low),
  Sim_97.5pct  = c(ppc_N$high, ppc_R$high),
  PPC_p_value  = c(ppc_N$p_val, ppc_R$p_val)
)
ppc_table$Inside_95pct <- ppc_table$Observed >= ppc_table$Sim_2.5pct &
  ppc_table$Observed <= ppc_table$Sim_97.5pct
print(ppc_table, row.names = FALSE)
write.csv(ppc_table, file.path(out_dir, "ppc_table.csv"), row.names = FALSE)

if (all(ppc_table$Inside_95pct)) {
  cat("\nPPC RESULT: observed counts are inside the simulated 95% range for both groups.\n")
} else {
  cat("\nPPC RESULT: at least one observed count is OUTSIDE the simulated range. \n")
}

# ---------- 6. FIGURE 2: PPC HISTOGRAMS ----------
png(file.path(out_dir, "02_posterior_predictive_check.png"), width = 1500, height = 900, res = 160)
par(mfrow = c(1, 2), mar = c(5, 4, 4, 1))

hist(ppc_N$y_rep, breaks = 30, col = "skyblue", border = "white",
     main = "PPC: New Visitors", xlab = "Number of purchases (simulated)")
abline(v = y_N, col = "red", lwd = 3)
legend("topright", legend = paste("Observed =", y_N), col = "red", lwd = 3, bty = "n")

hist(ppc_R$y_rep, breaks = 30, col = "skyblue", border = "white",
     main = "PPC: Returning Visitors", xlab = "Number of purchases (simulated)")
abline(v = y_R, col = "red", lwd = 3)
legend("topright", legend = paste("Observed =", y_R), col = "red", lwd = 3, bty = "n")
dev.off()

cat("\nSaved tables and figures in Part5_Output/\n")

