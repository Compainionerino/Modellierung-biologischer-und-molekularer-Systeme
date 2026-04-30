source("repressilator.R")
source("toggle_switch.R")

valid_coupling_directions <- c(
  "oscillator_to_switch",
  "switch_to_oscillator",
  "bidirectional"
)


linear_coupling <- function(input, A, B) {
  A * input + B
}

apply_toggle_perturbation <- function(t, parameters) {
  perturbed_parameters <- parameters

  if (!isTRUE(parameters$toggle_perturbation_enabled)) {
    return(perturbed_parameters)
  }

  in_window <- t >= parameters$perturbation_start && t <= parameters$perturbation_end
  #return unchanged parameters if not in pertubation window
  if (!in_window) {
    return(perturbed_parameters)
  }

  if (!parameters$perturbation_parameter %in% c("b1", "b2")) {
    stop("perturbation_parameter must be either 'b1' or 'b2'.")
  }

  perturbed_parameters[[parameters$perturbation_parameter]] <- parameters$perturbation_value
  perturbed_parameters
}

apply_coupling <- function(state, parameters) {
  direction <- parameters$coupling_direction
  coupled_parameters <- parameters

  if (!direction %in% valid_coupling_directions) {
    stop(
      "Unknown coupling_direction. Use one of: ",
      paste(valid_coupling_directions, collapse = ", ")
    )
  }

  if (direction == "oscillator_to_switch" || direction == "bidirectional") {
    # Repressilator protein P1 acts as the driver for toggle synthesis a1.
    coupled_parameters$a1 <- linear_coupling(
      input = state[["P1"]],
      A = parameters$A2,
      B = parameters$B2
    )
  }

  if (direction == "switch_to_oscillator" || direction == "bidirectional") {
    # Toggle protein X acts as the driver for repressilator transcription alpha1.
    coupled_parameters$alpha1 <- linear_coupling(
      input = state[["X"]],
      A = parameters$A1,
      B = parameters$B1
    )
  }

  coupled_parameters
}

coupled_model_ode <- function(t, state, parameters) {
  perturbed_parameters <- apply_toggle_perturbation(t, parameters)
  coupled_parameters <- apply_coupling(state, perturbed_parameters)

  derivatives <- c(
    repressilator_derivatives(state, coupled_parameters),
    toggle_switch_derivatives(state, coupled_parameters)
  )

  list(derivatives)
}

perturbation_trace <- function(out_df, parameters) {
  if (!isTRUE(parameters$toggle_perturbation_enabled)) {
    return(NULL)
  }

  data.frame(
    time = out_df$time,
    parameter = parameters$perturbation_parameter,
    value = ifelse(
      out_df$time >= parameters$perturbation_start &
        out_df$time <= parameters$perturbation_end,
      parameters$perturbation_value,
      parameters[[parameters$perturbation_parameter]]
    )
  )
}

effective_coupling_trace <- function(out_df, parameters) {
  traces <- list()

  if (
    parameters$coupling_direction == "switch_to_oscillator" ||
      parameters$coupling_direction == "bidirectional"
  ) {
    traces[["alpha1"]] <- data.frame(
      time = out_df$time,
      parameter = "alpha1",
      value = linear_coupling(out_df$X, parameters$A1, parameters$B1)
    )
  }

  if (
    parameters$coupling_direction == "oscillator_to_switch" ||
      parameters$coupling_direction == "bidirectional"
  ) {
    traces[["a1"]] <- data.frame(
      time = out_df$time,
      parameter = "a1",
      value = linear_coupling(out_df$P1, parameters$A2, parameters$B2)
    )
  }

  do.call(rbind, traces)
}
