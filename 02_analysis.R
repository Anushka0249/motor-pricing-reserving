policy <- read.csv("policies.csv")
claims <- read.csv("claims.csv")
ledger <- read.csv("ledger.csv")

# STEP 1: reconcile claims register with finance ledger
duplicates <- ledger$claim_id[duplicated(ledger$claim_id)]
clean <- ledger[!duplicated(ledger$claim_id), ]
both <- merge(claims[, c("claim_id", "amount")], clean, by = "claim_id",
              all.x = TRUE, suffixes = c("_register", "_ledger"))
both$status <- ifelse(is.na(both$amount_ledger), "Missing in ledger",
                ifelse(both$amount_register != both$amount_ledger, "Amount mismatch", "Matched"))
exceptions <- rbind(
  both[both$status != "Matched", ],
  data.frame(claim_id = duplicates, amount_register = claims$amount[duplicates],
             amount_ledger = claims$amount[duplicates], status = "Duplicate in ledger"))
print(table(exceptions$status))
write.csv(exceptions, "exceptions.csv", row.names = FALSE)

# STEP 2: paid triangle (accident quarter by development quarter)
claims$dev <- claims$paid_quarter - claims$quarter
inc <- tapply(claims$amount, list(factor(claims$quarter, 1:12), factor(claims$dev, 0:11)), sum)
inc[is.na(inc)] <- 0
tri <- t(apply(inc, 1, cumsum))
for (i in 2:12) tri[i, (14 - i):12] <- NA
write.csv(tri, "triangle.csv", na = "")

# STEP 3: Chain Ladder and Bornhuetter-Ferguson
f <- sapply(1:11, function(j) sum(tri[1:(12 - j), j + 1]) / sum(tri[1:(12 - j), j]))
cdf <- c(rev(cumprod(rev(f))), 1)
latest <- sapply(1:12, function(i) tri[i, 13 - i])
cdf_q <- rev(cdf)
premium_q <- as.numeric(tapply(policy$premium, policy$quarter, sum))
ult_cl <- latest * cdf_q
elr <- sum(latest) / sum(premium_q / cdf_q)
ibnr_bf <- premium_q * elr * (1 - 1 / cdf_q)
cat("Chain Ladder reserve:", round(sum(ult_cl - latest)),
    " BF reserve:", round(sum(ibnr_bf)), "\n")

# reserve uncertainty (Mack method)
full <- tri
for (j in 1:11) for (i in (13 - j):12) full[i, j + 1] <- full[i, j] * f[j]
S <- sapply(1:11, function(j) sum(tri[1:(12 - j), j]))
sigma2 <- numeric(11)
for (j in 1:10) {
  r <- 1:(12 - j)
  sigma2[j] <- sum(tri[r, j] * (tri[r, j + 1] / tri[r, j] - f[j])^2) / (11 - j)
}
U <- full[, 12]
mse <- 0
for (i in 2:12) {
  k <- (13 - i):11
  v <- sigma2[k] / f[k]^2
  later <- if (i < 12) sum(U[(i + 1):12]) else 0
  mse <- mse + U[i]^2 * sum(v * (1 / full[i, k] + 1 / S[k])) + 2 * U[i] * later * sum(v / S[k])
}
cat("Mack standard error:", round(sqrt(mse)), "\n")

# STEP 4: pricing data (one row per policy)
cap <- 300000
claims$capped <- pmin(claims$amount, cap)
count <- table(factor(claims$policy_id, levels = policy$policy_id))
cost <- tapply(claims$capped, factor(claims$policy_id, levels = policy$policy_id), sum)
policy$n_claims <- as.numeric(count)
policy$cost <- ifelse(is.na(cost), 0, as.numeric(cost))
policy$developed <- policy$exposure / cdf_q[policy$quarter]

policy$vehicle <- relevel(factor(policy$vehicle), ref = "Hatchback")
policy$zone <- relevel(factor(policy$zone), ref = "NonMetro")
policy$veh_age <- factor(policy$veh_age)

# STEP 5: frequency and severity GLMs, fitted on quarters 1 to 8
train <- subset(policy, quarter <= 8)
test <- subset(policy, quarter > 8)
freq_model <- glm(n_claims ~ vehicle + zone + veh_age + offset(log(developed)),
                  family = poisson(link = "log"), data = train)
sev_model <- glm(cost / n_claims ~ vehicle + zone + veh_age, weights = n_claims,
                 family = Gamma(link = "log"), data = subset(train, n_claims > 0))
print(round(exp(coef(freq_model)), 3))
print(round(exp(coef(sev_model)), 3))

# STEP 6: test on quarters 9 to 12
expected <- predict(freq_model, test, type = "response") *
  predict(sev_model, test, type = "response")
ae <- sum(test$cost) / sum(expected)
cat("Actual / Expected on test data:", round(ae, 3), "\n")

# STEP 7: indicated annual premium
large_load <- sum(claims$amount) / sum(claims$capped)
trend <- 1.06 ^ 2
expense <- 0.25
profit <- 0.05
rates <- expand.grid(vehicle = levels(policy$vehicle), zone = levels(policy$zone),
                     veh_age = levels(policy$veh_age))
rates$developed <- 1
rates$frequency <- predict(freq_model, rates, type = "response")
rates$severity <- predict(sev_model, rates, type = "response")
rates$indicated <- rates$frequency * rates$severity * large_load * trend / (1 - expense - profit)
current <- aggregate(premium / exposure ~ vehicle + zone + veh_age, data = test, FUN = mean)
names(current)[4] <- "current"
rates <- merge(rates, current)
rates$change <- rates$indicated / rates$current - 1
rates$developed <- NULL
write.csv(rates, "rate_table.csv", row.names = FALSE)
print(rates)
cat("Large loss loading:", round(large_load, 3), "\n")

# STEP 8: exposure curve
y <- pmin(claims$amount / claims$idv, 1)
d <- seq(0, 1, 0.05)
G <- sapply(d, function(k) sum(pmin(y, k)) / sum(y))
write.csv(data.frame(d, G), "exposure_curve.csv", row.names = FALSE)
png("exposure_curve.png", width = 800, height = 600)
plot(d, G, type = "b", xlab = "Loss limit / IDV", ylab = "Share of expected loss")
abline(0, 1, lty = 2)
dev.off()

cat("Premium", sum(policy$premium), "Paid", sum(claims$amount), "Claims", nrow(claims),
    "BF ELR", round(elr, 3), "\n")
