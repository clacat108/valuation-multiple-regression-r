# Multiple regression valuation (simple) - EV/EBITDA explained by EBITDA margin
# Author: Claudio Giuseppe Cataldo
# Purpose: estimate implied EV/EBITDA multiple via OLS and derive implied Enterprise Value

# --- 1) Data (example peer set) ---
df <- data.frame(
  ebitda_margin = c(0.278, 0.257, 0.212, 0.207, 0.199, 0.183, 0.172, 0.170),
  ev_ebitda     = c(13.50, 15.49, 13.37,  8.98,  9.60, 11.26, 10.54,  8.26)
)

print(df)

# --- 2) Visual inspection ---
plot(
  x = df$ebitda_margin, y = df$ev_ebitda,
  main = "EV/EBITDA vs EBITDA margin (peer set)",
  xlab = "EBITDA margin", ylab = "EV/EBITDA",
  pch = 19
)

# --- 3) Model ---
model <- lm(ev_ebitda ~ ebitda_margin, data = df)
print(summary(model))

# Regression line
abline(model, lwd = 2)

# --- 4) Implied multiple for a target company ---
target_margin <- 0.1829  # <-- replace with your company margin
pred <- predict(model, newdata = data.frame(ebitda_margin = target_margin), interval = "prediction")
print(pred)

implied_multiple <- as.numeric(pred[1])
cat("\nImplied EV/EBITDA multiple:", round(implied_multiple, 2), "\n")

# --- 5) Implied Enterprise Value and Equity Value (optional) ---
target_ebitda <- 62.3  # <-- EBITDA in €m (example). Replace with real value.
implied_ev <- implied_multiple * target_ebitda
cat("Implied Enterprise Value (€m):", round(implied_ev, 2), "\n")
net_debt <- 111
implied_w <- implied_ev - net_debt
cat("Implied Equity Value (€m):", round(implied_w, 2), "\n")

