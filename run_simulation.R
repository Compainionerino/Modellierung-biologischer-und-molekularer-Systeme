library(deSolve)

source("coupling_functions.R")
source("simulation_config.R")

# =====================================================
# Configuration is defined in simulation_config.R
# =====================================================

cat("Loaded simulation config.\n")
cat("Coupling direction:", coupling_direction, "\n")
cat("Time points:", length(times), "\n")

# =====================================================
# Solve system
# =====================================================

cat("Starting ODE solve...\n")
out <- ode(
  y = state_init,
  times = times,
  func = coupled_model_ode,
  parms = parameters,
  method = "lsoda"
)
cat("ODE solve finished.\n")

out_df <- as.data.frame(out)
coupling_trace <- effective_coupling_trace(out_df, parameters)
toggle_perturbation <- perturbation_trace(out_df, parameters)

# =====================================================
# Plots
# =====================================================

cat("Writing plots...\n")
dir.create(plot_settings$output_dir, showWarnings = FALSE)

png(
  filename = file.path(plot_settings$output_dir, paste0("repressilator_dynamics_", coupling_direction, ".png")),
  width = plot_settings$width,
  height = plot_settings$height,
  res = plot_settings$res
)
matplot(
  out_df$time,
  out_df[, c("P1", "P2", "P3")],
  type = "l",
  lty = 1,
  lwd = 2,
  col = 1:3,
  xlab = "Time",
  ylab = "Protein concentration",
  main = paste("Repressilator dynamics -", coupling_direction)
)
if (!is.null(toggle_perturbation)) {
  rect(
    parameters$perturbation_start,
    par("usr")[3],
    parameters$perturbation_end,
    par("usr")[4],
    col = adjustcolor("grey70", alpha.f = 0.35),
    border = NA
  )
  matlines(
    out_df$time,
    out_df[, c("P1", "P2", "P3")],
    lty = 1,
    lwd = 2,
    col = 1:3
  )
}
legend(
  "right",
  legend = c("P1", "P2", "P3"),
  col = 1:3,
  lty = 1,
  lwd = 2,
  bty = "n"
)
dev.off()

png(
  filename = file.path(plot_settings$output_dir, paste0("toggle_switch_dynamics_", coupling_direction, ".png")),
  width = plot_settings$width,
  height = plot_settings$height,
  res = plot_settings$res
)
matplot(
  out_df$time,
  out_df[, c("X", "Y")],
  type = "l",
  lty = 1,
  lwd = 2,
  col = 1:2,
  xlab = "Time",
  ylab = "Concentration",
  main = paste("Toggle switch dynamics -", coupling_direction)
)
if (!is.null(toggle_perturbation)) {
  rect(
    parameters$perturbation_start,
    par("usr")[3],
    parameters$perturbation_end,
    par("usr")[4],
    col = adjustcolor("grey70", alpha.f = 0.35),
    border = NA
  )
  matlines(
    out_df$time,
    out_df[, c("X", "Y")],
    lty = 1,
    lwd = 2,
    col = 1:2
  )
}
legend(
  "right",
  legend = c("X", "Y"),
  col = 1:2,
  lty = 1,
  lwd = 2,
  bty = "n"
)
dev.off()
cat("Plots written to:", normalizePath(plot_settings$output_dir), "\n")

# =====================================================
# Print final state
# =====================================================

cat("\nFinal state:\n")
print(tail(out_df, 1))

cat("\nCoupling summary:\n")
cat("Direction:", coupling_direction, "\n")
if (coupling_direction == "switch_to_oscillator" || coupling_direction == "bidirectional") {
  cat("alpha1 = A1 * X + B1\n")
}
if (coupling_direction == "oscillator_to_switch" || coupling_direction == "bidirectional") {
  cat("a1 = A2 * P1 + B2\n")
}

if (!is.null(toggle_perturbation)) {
  cat("\nToggle perturbation:\n")
  cat(
    parameters$perturbation_parameter,
    "=", parameters$perturbation_value,
    "from t =", parameters$perturbation_start,
    "to t =", parameters$perturbation_end,
    "\n"
  )
}
