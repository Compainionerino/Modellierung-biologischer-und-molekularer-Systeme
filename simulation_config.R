# =====================================================
# Simulation configuration
# =====================================================

# Options:
# "oscillator_to_switch"   -> P1 controls toggle parameter a1
# "switch_to_oscillator"   -> X controls repressilator parameter alpha1
# "bidirectional"          -> X controls alpha1 and P1 controls a1
coupling_direction <- "bidirectional"

# =====================================================
# Repressilator parameters
# =====================================================

repressilator_parameters <- list(
  alpha1 = 100,
  alpha2 = 100,
  alpha3 = 100,
  beta1 = 5,
  beta2 = 5,
  beta3 = 5,
  gamma1 = 5,
  gamma2 = 5,
  gamma3 = 5,
  m = 2,
  tau = 0.2
)

# =====================================================
# Toggle switch parameters
# =====================================================

toggle_switch_parameters <- list(
  a1 = 2,
  a2 = 2,
  d1 = 1,
  d2 = 1,
  b1 = 0,
  b2 = 0,
  n = 4
)

# =====================================================
# Coupling parameters
# =====================================================

# A1 and B1 describe the toggle-to-repressilator link:
# alpha1 = A1 * X + B1
# Larger A1 means high X can more strongly raise alpha1 and push the
# repressilator towards oscillation.
#
# A2 and B2 describe the repressilator-to-toggle link:
# a1 = A2 * P1 + B2
# Larger A2 means repressilator protein P1 can more strongly raise a1
# and push the toggle switch toward the X-high/Y-low state.
coupling_parameters <- list(
  coupling_direction = coupling_direction,
  A1 = 50,
  B1 = 0,
  A2 = 0.21,
  B2 = 0
)

# =====================================================
# Toggle perturbation parameters
# =====================================================

perturbation_parameters <- list(
  toggle_perturbation_enabled = FALSE,
  # b1 pulse: switches X from low to high
  # b2 pulse: switches X from high to low
  perturbation_parameter = "b1",
  perturbation_value = 1,
  perturbation_start = 150,
  perturbation_end = 160
)

# =====================================================
# Initial conditions
# =====================================================

state_init <- c(
  M1 = 3.0,
  M2 = 2.8,
  M3 = 3.0,
  P1 = 2.5,
  P2 = 2.8,
  P3 = 3.0,
  X = 1.99,
  Y = 0.11
)

# =====================================================
# Time grid
# =====================================================

times <- seq(0, 300, by = 0.001)

# =====================================================
# Plot settings
# =====================================================

plot_settings <- list(
  output_dir = "Figures",
  width = 2200,
  height = 1400,
  res = 240
)

# Combined parameter object passed to deSolve.
parameters <- c(
  repressilator_parameters,
  toggle_switch_parameters,
  coupling_parameters,
  perturbation_parameters
)
