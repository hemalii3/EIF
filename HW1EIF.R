#HW 1 ECONOMETRICS IN FINANCE. QUE1 TO 3 R CODE.

#QUE 1
set.seed(123)
alpha <- 1
lambda <- 2
n <- 1000
# step 1
Y <- runif(n, 0, lambda)
# step 2
gamma_hat <- lambda * exp(-Y) * Y^(alpha - 1)
# step3
running_mean <- cumsum(gamma_hat) / seq_len(n)
# step4
se <- sapply(seq_len(n), function(i) {
  if (i == 1) return(0)
  sd(gamma_hat[1:i]) / sqrt(i)
})
lower <- running_mean - 1.645 * se
upper <- running_mean + 1.645 * se
# step5
ymin <- min(c(lower, upper, running_mean), na.rm = TRUE)
ymax <- max(c(lower, upper, running_mean), na.rm = TRUE)
# step6
plot(running_mean, type = "l", col = "black", ylim = c(ymin, ymax),
     ylab = "Estimate", xlab = "index",
     main = expression(paste(" ", gamma(1, 2))))
lines(lower, col = "grey", lty = 2)
lines(upper, col = "red", lty = 2)
abline(h = 1 - exp(-2), col = "orange", lwd = 2)
legend("bottomright", legend = c("EST", "90% ", "TV"),
       col = c("black", "red", "orange"), lty = c(1, 2, 1), cex = 0.8)
# step7
mc_estimate <- running_mean[n]
true_value <- gamma(1) * pgamma(2, shape = 1)
true_value
# step8
cat("Monte Carlo estimate (n=1000):", mc_estimate, "\n")
cat("IGamma(1, 2) from zipfR:", true_value, "\n")
cat("Absolute error:", abs(mc_estimate - true_value), "\n")

#QUE 2

