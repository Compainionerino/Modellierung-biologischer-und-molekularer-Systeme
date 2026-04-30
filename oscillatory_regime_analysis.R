library(deSolve)

source("coupling_functions.R")
source("simulation_config.R")


alpha_hopf <- 6.3
a_sn1 <- 1.4
a_sn2 <- 6.8

oscillation_parameters <- parameters
oscillation_parameters$coupling_direction <- "bidirectional"
oscillation_parameters$A1 <- 100
oscillation_parameters$B1 <- 0
oscillation_parameters$A2 <- 0.30
oscillation_parameters$B2 <- 0
oscillation_parameters$toggle_perturbation_enabled <- FALSE

analysis_times <- seq(0, 300, by = 0.01)

cat("Starte Simulation fuer anhaltende Oszillationen...\n")
out <- ode(
  y = state_init,
  times = analysis_times,
  func = coupled_model_ode,
  parms = oscillation_parameters,
  method = "lsoda"
)

out_df <- as.data.frame(out)
out_df$alpha1_eff <- linear_coupling(out_df$X, oscillation_parameters$A1, oscillation_parameters$B1)
out_df$a1_eff <- linear_coupling(out_df$P1, oscillation_parameters$A2, oscillation_parameters$B2)

dir.create(plot_settings$output_dir, showWarnings = FALSE)

png(
  filename = file.path(plot_settings$output_dir, "oszillatorisches_regime_detail.png"),
  width = plot_settings$width,
  height = plot_settings$height,
  res = plot_settings$res
)

old_par <- par(no.readonly = TRUE)
par(mfrow = c(2, 2), mar = c(4.5, 4.8, 3.2, 1.2), oma = c(0, 0, 2.5, 0))

matplot(
  out_df$time,
  out_df[, c("X", "Y")],
  type = "l",
  lty = 1,
  lwd = 2,
  col = c("#1F1F1F", "#D93025"),
  xlab = "Zeit",
  ylab = "Konzentration",
  main = "Toggle Switch"
)
legend(
  "right",
  legend = c("X", "Y"),
  col = c("#1F1F1F", "#D93025"),
  lty = 1,
  lwd = 2,
  bty = "n"
)

matplot(
  out_df$time,
  out_df[, c("P1", "P2", "P3")],
  type = "l",
  lty = 1,
  lwd = 2,
  col = c("#1F1F1F", "#D93025", "#35A853"),
  xlab = "Zeit",
  ylab = "Proteinkonzentration",
  main = "Repressilator-Proteine"
)
legend(
  "right",
  legend = c("P1", "P2", "P3"),
  col = c("#1F1F1F", "#D93025", "#35A853"),
  lty = 1,
  lwd = 2,
  bty = "n"
)

plot(
  out_df$time,
  out_df$alpha1_eff,
  type = "l",
  lwd = 2,
  col = "#5B8DEF",
  ylim = c(0, max(alpha_hopf * 1.1, out_df$alpha1_eff)),
  xlab = "Zeit",
  ylab = "Effektiver Parameter",
  main = "alpha1(t) = A1 * X(t)"
)
abline(h = alpha_hopf, col = "#D93025", lty = 2, lwd = 2)
legend(
  "right",
  legend = c("alpha1(t)", "Hopf-Schwelle"),
  col = c("#5B8DEF", "#D93025"),
  lty = c(1, 2),
  lwd = 2,
  bty = "n"
)

plot(
  out_df$time,
  out_df$a1_eff,
  type = "l",
  lwd = 2,
  col = "#F9AB00",
  ylim = c(0, max(a_sn2 * 1.1, out_df$a1_eff)),
  xlab = "Zeit",
  ylab = "Effektiver Parameter",
  main = "a1(t) = A2 * P1(t)"
)
abline(h = a_sn1, col = "#5B8DEF", lty = 2, lwd = 2)
abline(h = a_sn2, col = "#D93025", lty = 2, lwd = 2)
legend(
  "right",
  legend = c("a1(t)", "SN1-Schwelle", "SN2-Schwelle"),
  col = c("#F9AB00", "#5B8DEF", "#D93025"),
  lty = c(1, 2, 2),
  lwd = 2,
  bty = "n"
)

mtext(
  "Anhaltende Oszillationen: A1 = 100, A2 = 0.30, B1 = B2 = 0",
  outer = TRUE,
  cex = 1.2,
  font = 2
)

par(old_par)
dev.off()

write.csv(
  out_df,
  file = file.path(plot_settings$output_dir, "oszillatorisches_regime_detail.csv"),
  row.names = FALSE
)

tail_df <- subset(out_df, time > max(out_df$time) * 0.5)

cat("Simulation abgeschlossen.\n")
cat("Finales X:", tail(out_df$X, 1), "\n")
cat("Finales Y:", tail(out_df$Y, 1), "\n")
cat("alpha1(t) in zweiter Simulationshaelfte:", min(tail_df$alpha1_eff), "bis", max(tail_df$alpha1_eff), "\n")
cat("a1(t) in zweiter Simulationshaelfte:", min(tail_df$a1_eff), "bis", max(tail_df$a1_eff), "\n")
cat("Grafik gespeichert in:", file.path(normalizePath(plot_settings$output_dir), "oszillatorisches_regime_detail.png"), "\n")
