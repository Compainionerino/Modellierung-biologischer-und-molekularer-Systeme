toggle_switch_derivatives <- function(state, parameters) {
  with(as.list(c(state, parameters)), {
    dX <- a1 / (1 + Y^n) - d1 * X + b1
    dY <- a2 / (1 + X^n) - d2 * Y + b2

    c(X = dX, Y = dY)
  })
}

toggle_switch_ode <- function(t, state, parameters) {
  list(toggle_switch_derivatives(state, parameters))
}
