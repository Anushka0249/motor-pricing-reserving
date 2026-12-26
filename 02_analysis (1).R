library(MASS)
set.seed(1)
policy <- read.csv("policies.csv")
claims <- read.csv("claims.csv")
ledger <- read.csv("ledger.csv")

# 1. Data check: claims register against finance ledger
duplicates <- sum(duplicated(ledger$claim_id))
clean <- ledger[!duplicated(ledger$claim_id), ]
both <- merge(claims, clean, by = "claim_id", all.x = TRUE, suffixes = c("", "_ledger"))
missing <- sum(is.na(both$amount_ledger))
mismatch <- sum(both$amount != both$amount_ledger, na.rm = TRUE)
cat("Duplicates:", duplicates, " Missing:", missing, " Mismatches:", mismatch, "\n")

# 2. Reserving (CM2): run-off triangle, Chain Ladder and BF
claims$dev <- claims$paid_quarter - claims$quarter
inc <- tapply(claims$amount, list(factor(claims$quarter, 1:12), factor(claims$dev, 0:11)), sum)
inc[is.na(inc)] <- 0
tri <- t(apply(inc, 1, cumsum))
f <- numeric(11)
for (j in 1:11) f[j] <- sum(tri[1:(12 - j), j + 1]) / sum(tri[1:(12 - j), j])
cdf <- rev(c(rev(cumprod(rev(f))), 1))
latest <- numeric(12)
for (i in 1:12) latest[i] <- tri[i, 13 - i]
premium <- as.numeric(tapply(policy$premium, policy$quarter, sum))
ultimate <- latest * cdf
loss_ratio <- sum(latest) / sum(premium / cdf)
bf <- premium * loss_ratio * (1 - 1 / cdf)
cat("Chain Ladder:", round(sum(ultimate - latest)), " BF:", round(sum(bf)), "\n")

# 3. Claim frequency (CS1): chi-square test of Poisson, quarters 1 to 8
n_claims <- as.numeric(table(factor(claims$policy_id, levels = policy$policy_id)))
old <- n_claims[policy$quarter <= 8]
lambda <- mean(old)
observed <- c(sum(old == 0), sum(old == 1), sum(old >= 2))
prob <- c(dpois(0, lambda), dpois(1, lambda), 1 - ppois(1, lambda))
chi <- sum((observed - length(old) * prob)^2 / (length(old) * prob))
cat("lambda:", round(lambda, 4), " chi-square:", round(chi, 2),
    " p-value:", round(1 - pchisq(chi, 1), 3), "\n")

# 4. Claim size (CS1, CS2): fit distributions and compare AIC
x <- claims$amount / 1000
fit_ln <- fitdistr(x, "lognormal")
fit_ga <- suppressWarnings(fitdistr(x, "gamma"))
fit_wb <- suppressWarnings(fitdistr(x, "weibull"))
print(AIC(fit_ln, fit_ga, fit_wb))

# 5. Pricing (CS1): Poisson and Gamma GLMs
cap <- 300000
claims$capped <- pmin(claims$amount, cap)
cost <- tapply(claims$capped, factor(claims$policy_id, levels = policy$policy_id), sum)
policy$n_claims <- n_claims
policy$cost <- ifelse(is.na(cost), 0, as.numeric(cost))
policy$developed <- policy$exposure / cdf[policy$quarter]
policy$vehicle <- relevel(factor(policy$vehicle), ref = "Hatchback")
policy$zone <- relevel(factor(policy$zone), ref = "NonMetro")
train <- subset(policy, quarter <= 8)
test <- subset(policy, quarter > 8)
freq_model <- glm(n_claims ~ vehicle + zone + veh_age + offset(log(developed)),
                  family = poisson(link = "log"), data = train)
sev_model <- glm(cost / n_claims ~ vehicle + zone + veh_age, weights = n_claims,
                 family = Gamma(link = "log"), data = subset(train, n_claims > 0))
summary(freq_model)
print(round(exp(coef(freq_model)), 3))
print(round(exp(coef(sev_model)), 3))
expected <- predict(freq_model, test, type = "response") *
  predict(sev_model, test, type = "response")
cat("Actual / Expected:", round(sum(test$cost) / sum(expected), 3), "\n")

# 6. Indicated premium
loading <- sum(claims$amount) / sum(claims$capped)
rates <- expand.grid(vehicle = levels(policy$vehicle), zone = levels(policy$zone),
                     veh_age = sort(unique(policy$veh_age)))
rates$developed <- 1
rates$indicated <- predict(freq_model, rates, type = "response") *
  predict(sev_model, rates, type = "response") * loading * 1.06^2 / (1 - 0.25 - 0.05)
rates$developed <- NULL
print(rates)

# 7. Risk (CS2): simulate next year's total claims (compound Poisson)
annual_rate <- sum(n_claims) / sum(policy$developed)
cars <- 5000
total <- replicate(10000, sum(sample(claims$amount, rpois(1, annual_rate * cars), replace = TRUE)))
cat("Mean:", round(mean(total)), " SD:", round(sd(total)),
    " 99.5% VaR:", round(quantile(total, 0.995)), "\n")
hist(total, breaks = 50, main = "Simulated annual claims", xlab = "Rupees")
