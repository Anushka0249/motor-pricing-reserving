set.seed(123)
n <- 60000
policy <- data.frame(
  policy_id = 1:n,
  quarter = rep(1:12, each = n / 12),
  vehicle = sample(c("Hatchback", "Sedan", "SUV"), n, TRUE, c(0.5, 0.2, 0.3)),
  zone = sample(c("NonMetro", "Metro"), n, TRUE, c(0.55, 0.45)),
  veh_age = sample(c("0-2", "3-6", "7+"), n, TRUE, c(0.35, 0.40, 0.25)),
  exposure = 0.25)

base_idv <- c(Hatchback = 450000, Sedan = 700000, SUV = 1100000)
age_value <- c("0-2" = 1, "3-6" = 0.7, "7+" = 0.45)
policy$idv <- round(base_idv[policy$vehicle] * age_value[policy$veh_age] * runif(n, 0.85, 1.15))
policy$premium <- round(policy$idv * 0.026 * policy$exposure)

freq <- 0.18 * ifelse(policy$zone == "Metro", 1.3, 1) *
  ifelse(policy$vehicle == "SUV", 1.15, 1) * ifelse(policy$veh_age == "7+", 0.85, 1)
count <- rpois(n, freq * policy$exposure)

claims <- policy[rep(1:n, count), c("policy_id", "quarter", "idv")]
m <- nrow(claims)
total_loss <- runif(m) < 0.02
ratio <- ifelse(total_loss, runif(m, 0.75, 1), rbeta(m, 1.2, 14))
claims$amount <- round(ratio * claims$idv)
delay <- sample(0:4, m, TRUE, c(0.62, 0.25, 0.08, 0.03, 0.02)) + total_loss
claims$paid_quarter <- claims$quarter + delay
claims <- claims[claims$paid_quarter <= 12, ]
claims <- data.frame(claim_id = 1:nrow(claims), claims)

ledger <- claims[, c("claim_id", "amount")]
wrong <- sample(nrow(ledger), 15)
ledger$amount[wrong[1:6]] <- ledger$amount[wrong[1:6]] + 5000
ledger <- rbind(ledger[-wrong[7:10], ], ledger[wrong[11:15], ])

write.csv(policy, "policies.csv", row.names = FALSE)
write.csv(claims, "claims.csv", row.names = FALSE)
write.csv(ledger, "ledger.csv", row.names = FALSE)
