library(deSolve)

source("coupling_functions.R")
source("simulation_config.R")

# =====================================================
# Qualitative parameter map for bidirectional coupling
# =====================================================

# Thresholds reported by Gonze for the uncoupled modules.
alpha_hopf <- 6.3
a_sn1 <- 1.4
a_sn2 <- 6.8


map_times <- seq(0, 300, by = 0.05)

A1_values <- c(0, 5, 10, 25, 50, 75, 100)
A2_values <- c(0, 0.05, 0.10, 0.15, 0.21, 0.30, 0.50)

classify_regime <- function(amp_p1, amp_x, x_final, y_final, alpha_max, a1_min, a1_max) {
  if (amp_p1 < 0.05 && amp_x < 0.05) {
    if (x_final > y_final) {
      return("stationary_X_high")
    }
    return("stationary_X_low")
  }

  if (amp_x > 1.0 && a1_min < a_sn1 && a1_max > a_sn2) {
    return("strong_toggle_switching")
  }

  if (amp_p1 > 0.5 && amp_x < 0.3 && alpha_max > alpha_hopf) {
    return("repressilator_oscillation")
  }

  if (amp_p1 > 0.05 || amp_x > 0.05) {
    return("weak_or_transient_dynamics")
  }

  "unclassified"
}

simulate_parameter_set <- function(A1, A2) {
  current_parameters <- parameters
  current_parameters$coupling_direction <- "bidirectional"
  current_parameters$A1 <- A1
  current_parameters$A2 <- A2
  current_parameters$B1 <- 0
  current_parameters$B2 <- 0
  current_parameters$toggle_perturbation_enabled <- FALSE

  out <- ode(
    y = state_init,
    times = map_times,
    func = coupled_model_ode,
    parms = current_parameters,
    method = "lsoda"
  )

  out_df <- as.data.frame(out)
  tail_df <- subset(out_df, time > max(out_df$time) * 0.5)

  alpha1_eff <- linear_coupling(tail_df$X, A1, 0)
  a1_eff <- linear_coupling(tail_df$P1, A2, 0)

  amp_p1 <- max(tail_df$P1) - min(tail_df$P1)
  amp_x <- max(tail_df$X) - min(tail_df$X)
  final_state <- tail(out_df, 1)

  alpha_min <- min(alpha1_eff)
  alpha_max <- max(alpha1_eff)
  a1_min <- min(a1_eff)
  a1_max <- max(a1_eff)

  data.frame(
    A1 = A1,
    A2 = A2,
    alpha_min = alpha_min,
    alpha_max = alpha_max,
    a1_min = a1_min,
    a1_max = a1_max,
    amp_P1 = amp_p1,
    amp_X = amp_x,
    X_final = final_state$X,
    Y_final = final_state$Y,
    regime = classify_regime(
      amp_p1 = amp_p1,
      amp_x = amp_x,
      x_final = final_state$X,
      y_final = final_state$Y,
      alpha_max = alpha_max,
      a1_min = a1_min,
      a1_max = a1_max
    )
  )
}

cat("Starting parameter scan...\n")
parameter_map <- do.call(
  rbind,
  lapply(A1_values, function(A1) {
    do.call(
      rbind,
      lapply(A2_values, function(A2) {
        cat("A1 =", A1, "A2 =", A2, "\n")
        simulate_parameter_set(A1, A2)
      })
    )
  })
)

dir.create(plot_settings$output_dir, showWarnings = FALSE)

write.csv(
  parameter_map,
  file = file.path(plot_settings$output_dir, "bidirectional_parameter_map.csv"),
  row.names = FALSE
)

regime_colors <- c(
  stationary_X_low = "#5B8DEF",
  stationary_X_high = "#35A853",
  repressilator_oscillation = "#F9AB00",
  strong_toggle_switching = "#D93025",
  weak_or_transient_dynamics = "#9AA0A6",
  unclassified = "#FFFFFF"
)

regime_labels <- c(
  stationary_X_low = "stationär: X niedrig",
  stationary_X_high = "stationär: X hoch",
  repressilator_oscillation = "Repressilator-Oszillation",
  strong_toggle_switching = "starke Toggle-Dynamik",
  weak_or_transient_dynamics = "schwach/vorübergehend",
  unclassified = "unclassified"
)

observed_regimes <- names(regime_colors)[names(regime_colors) %in% unique(parameter_map$regime)]

png(
  filename = file.path(plot_settings$output_dir, "bidirectional_parameter_map.png"),
  width = plot_settings$width,
  height = plot_settings$height,
  res = plot_settings$res
)

layout(matrix(c(1, 2), nrow = 1), widths = c(4.5, 1.7))

old_par <- par(no.readonly = TRUE)
par(mar = c(5, 5, 4, 1))

# Use equally spaced grid coordinates, while keeping the original parameter
# values as axis labels. This makes the parameter map more compact and readable.
parameter_map$A1_index <- match(parameter_map$A1, A1_values)
parameter_map$A2_index <- match(parameter_map$A2, A2_values)

plot(
  NA,
  xlim = c(0.5, length(A1_values) + 0.5),
  ylim = c(0.5, length(A2_values) + 0.5),
  xaxt = "n",
  yaxt = "n",
  xlab = "A1: Toggle -> Repressilator",
  ylab = "A2: Repressilator -> Toggle",
  main = "Parameterkarte der bidirektionalen Kopplung",
  asp = 1
)

for (i in seq_len(nrow(parameter_map))) {
  rect(
    parameter_map$A1_index[i] - 0.45,
    parameter_map$A2_index[i] - 0.45,
    parameter_map$A1_index[i] + 0.45,
    parameter_map$A2_index[i] + 0.45,
    col = regime_colors[parameter_map$regime[i]],
    border = "white",
    lwd = 2
  )
}

axis(1, at = seq_along(A1_values), labels = A1_values)
axis(2, at = seq_along(A2_values), labels = A2_values, las = 1)
box()

par(mar = c(5, 0, 4, 1))
plot.new()
legend(
  "center",
  legend = regime_labels[observed_regimes],
  fill = regime_colors[observed_regimes],
  border = "white",
  bty = "n",
  cex = 1.05
)

par(old_par)

dev.off()

cat("Parameter map written to:", normalizePath(plot_settings$output_dir), "\n")
