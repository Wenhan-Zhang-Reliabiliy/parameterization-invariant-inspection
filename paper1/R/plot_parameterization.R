results <- read.csv("paper1/output/parameterization_results.csv")
weighted <- do.call(rbind, lapply(c(1, 2, 10), function(scale) {
  x <- read.csv(paste0("paper1/output/weighted_trace_scale_", scale, "_scenario_1.csv"))
  data.frame(scenario = x$scenario, replicate = x$replicate, policy = "Weighted-full",
             schedule = x$schedule, stress_scale = scale)
}))
results <- rbind(results[, c("scenario", "replicate", "policy", "schedule", "stress_scale")],
                 weighted)
example <- results[results$scenario == "Two-stress baseline" & results$replicate == 1, ]
colors <- c(`2` = "#E69F00", `10` = "#0072B2")
policies <- c("Trace-full", "Weighted-full", "Reliability-full")

plot_schedules <- function() {
  par(mfrow = c(1, 3), mar = c(4.8, 4.5, 2.5, 0.7), oma = c(0, 0, 3.5, 0))
  for (policy in policies) {
    baseline_row <- example[example$policy == policy & example$stress_scale == 1, ]
    baseline <- as.numeric(strsplit(baseline_row$schedule, ";", fixed = TRUE)[[1]])
    plot(NA, xlim = c(0.8, 5.2), ylim = c(0, 45), xlab = "Inspection index",
         ylab = "Absolute time shift (h)", main = policy, bty = "n", xaxt = "n")
    axis(1, at = 1:5)
    abline(h = seq(10, 40, 10), col = "#E5E5E5", lty = 1)
    abline(h = 0, col = "#777777", lty = 2)
    for (scale in c(2, 10)) {
      x <- example[example$policy == policy & example$stress_scale == scale, ]
      stopifnot(nrow(x) == 1)
      times <- as.numeric(strsplit(x$schedule, ";", fixed = TRUE)[[1]])
      shifts <- abs(times - baseline)
      lines(1:5, shifts, col = colors[as.character(scale)], lwd = 1.7)
      points(1:5, shifts, pch = 19, cex = 1.1, col = colors[as.character(scale)])
    }
    if (policy == "Weighted-full") {
      legend("top", c("Scale 2 vs. 1", "Scale 10 vs. 1"), col = colors,
             pch = 19, lty = 1, horiz = TRUE, bty = "n")
    }
  }
}

cairo_pdf("paper1/output/parameterization_schedules.pdf", width = 12, height = 4.8)
plot_schedules()
dev.off()
png("paper1/output/parameterization_schedules.png", width = 12, height = 4.8,
    units = "in", res = 180)
plot_schedules()
dev.off()
