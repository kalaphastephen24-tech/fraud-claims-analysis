# Insurance claims fraud analysis (base R only)
# Run from the project root: Rscript R/fraud_analysis.R
d <- read.csv("data/insurance_claims.csv", stringsAsFactors = FALSE)
dir.create("output", showWarnings = FALSE)

# 1. Clean ------------------------------------------------------------------
# "?" means the field was not recorded; "None" in authorities_contacted is a real category.
d[d == "?"] <- "Unknown"
d$fraud <- as.integer(d$fraud_reported == "Y")
d$major_damage <- as.integer(d$incident_severity == "Major Damage")
d$high_risk_hobby <- as.integer(d$insured_hobbies %in% c("chess", "cross-fit"))
d$no_authorities <- as.integer(d$authorities_contacted == "None")
d$claim_10k <- d$total_claim_amount / 10000
d$incident_type <- relevel(factor(d$incident_type), ref = "Multi-vehicle Collision")
cat("Rows:", nrow(d), " Fraud rate:", round(mean(d$fraud), 3), "\n")
cat("Negative umbrella_limit rows (data error, not used):", sum(d$umbrella_limit < 0), "\n")

# 2. Explore: fraud rate by group ---------------------------------------------
rate_by <- function(v) {
  t <- aggregate(fraud ~ d[[v]], data = d, FUN = function(x) c(n = length(x), rate = mean(x)))
  out <- data.frame(group = t[[1]], claims = t$fraud[, "n"], fraud_rate = round(t$fraud[, "rate"], 3))
  out[order(-out$fraud_rate), ]
}
for (v in c("incident_severity", "incident_type", "insured_hobbies", "authorities_contacted"))
  write.csv(rate_by(v), paste0("output/fraud_rate_by_", v, ".csv"), row.names = FALSE)

png("output/fraud_rate_by_severity.png", 800, 500, res = 110)
r <- rate_by("incident_severity")
barplot(r$fraud_rate, names.arg = r$group, col = "steelblue", ylim = c(0, 0.7),
        ylab = "Fraud rate", main = "Fraud rate by incident severity")
abline(h = mean(d$fraud), lty = 2, col = "firebrick")
dev.off()

png("output/fraud_rate_by_hobby.png", 900, 600, res = 110)
r <- rate_by("insured_hobbies")
par(mar = c(4, 9, 3, 1))
barplot(rev(r$fraud_rate), names.arg = rev(r$group), horiz = TRUE, las = 1, col = "steelblue",
        xlab = "Fraud rate", main = "Fraud rate by insured hobby")
abline(v = mean(d$fraud), lty = 2, col = "firebrick")
dev.off()

# 3. Model: logistic regression with a held-out test set ----------------------
set.seed(2026)
test <- unlist(lapply(split(seq_len(nrow(d)), d$fraud), function(i) sample(i, round(0.3 * length(i)))))
train_d <- d[-test, ]; test_d <- d[test, ]
# Full model first, to check whether the extra factors add anything
full <- glm(fraud ~ major_damage + high_risk_hobby + incident_type + no_authorities +
              claim_10k + number_of_vehicles_involved + witnesses, data = train_d, family = binomial)
print(summary(full))
# Final model: only the two factors that are significant (lower AIC, same test accuracy)
model <- glm(fraud ~ major_damage + high_risk_hobby, data = train_d, family = binomial)
cat("AIC full:", round(AIC(full), 1), " AIC final:", round(AIC(model), 1), "\n")
print(summary(model))
co <- coef(summary(model))
write.csv(data.frame(term = rownames(co), round(co, 4), odds_ratio = round(exp(co[, 1]), 3)),
          "output/model_coefficients.csv", row.names = FALSE)

# 4. Evaluate on unseen data --------------------------------------------------
auc <- function(p, y) { n1 <- sum(y == 1); n0 <- sum(y == 0)
  (sum(rank(p)[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0) }
test_d$prob <- predict(model, test_d, type = "response")
train_d$prob <- predict(model, train_d, type = "response")
metrics <- function(th) { pred <- as.integer(test_d$prob >= th); y <- test_d$fraud
  tp <- sum(pred == 1 & y == 1); fp <- sum(pred == 1 & y == 0)
  fn <- sum(pred == 0 & y == 1); tn <- sum(pred == 0 & y == 0)
  data.frame(threshold = th, tp, fp, fn, tn, precision = round(tp / (tp + fp), 3),
             recall = round(tp / (tp + fn), 3), accuracy = round((tp + tn) / length(y), 3)) }
res <- do.call(rbind, lapply(c(0.3, 0.5), metrics))
cat("Train AUC:", round(auc(train_d$prob, train_d$fraud), 3),
    " Test AUC:", round(auc(test_d$prob, test_d$fraud), 3), "\n")
cat("Test fraud rate:", round(mean(test_d$fraud), 3), " 'Always No' accuracy:", round(1 - mean(test_d$fraud), 3), "\n")
print(res)
write.csv(res, "output/test_metrics.csv", row.names = FALSE)
write.csv(data.frame(set = c("train", "test"),
                     auc = round(c(auc(train_d$prob, train_d$fraud), auc(test_d$prob, test_d$fraud)), 3)),
          "output/auc.csv", row.names = FALSE)

full_prob <- predict(full, test_d, type = "response")
cat("Full model test AUC:", round(auc(full_prob, test_d$fraud), 3), "\n")

# Risk segments (whole dataset)
d$segment <- ifelse(d$major_damage == 1 & d$high_risk_hobby == 1, "Major damage + chess/cross-fit",
             ifelse(d$major_damage == 1, "Major damage only",
             ifelse(d$high_risk_hobby == 1, "Chess/cross-fit only", "Neither")))
seg <- aggregate(fraud ~ segment, data = d, FUN = function(x) c(n = length(x), fraud = sum(x), rate = round(mean(x), 3)))
seg <- data.frame(segment = seg$segment, claims = seg$fraud[, "n"], fraud_cases = seg$fraud[, "fraud"], fraud_rate = seg$fraud[, "rate"])
print(seg); write.csv(seg, "output/risk_segments.csv", row.names = FALSE)

# Lift: fraud rate in the top-scored 30% of test claims vs overall
top <- test_d[order(-test_d$prob), ][seq_len(round(0.3 * nrow(test_d))), ]
cat("Fraud rate in top 30% scored:", round(mean(top$fraud), 3), "vs overall", round(mean(test_d$fraud), 3), "\n")

# ROC curve
th <- sort(unique(c(0, test_d$prob, 1)), decreasing = TRUE)
tpr <- sapply(th, function(t) mean(test_d$prob[test_d$fraud == 1] >= t))
fpr <- sapply(th, function(t) mean(test_d$prob[test_d$fraud == 0] >= t))
png("output/roc_curve.png", 650, 650, res = 110)
plot(fpr, tpr, type = "l", lwd = 2, col = "steelblue", xlab = "False positive rate",
     ylab = "True positive rate", main = paste("ROC curve (test AUC =", round(auc(test_d$prob, test_d$fraud), 3), ")"))
abline(0, 1, lty = 2, col = "grey50")
dev.off()

write.csv(test_d[, c("policy_number", "fraud", "prob")], "output/test_predictions.csv", row.names = FALSE)

# Cleaned modelling data used by the Excel workbook
keep <- c("policy_number", "incident_severity", "incident_type", "insured_hobbies", "authorities_contacted",
          "total_claim_amount", "number_of_vehicles_involved", "witnesses", "fraud")
write.csv(d[, keep], "output/clean_claims.csv", row.names = FALSE)
