repressilator_derivatives <- function(state, parameters) {
  with(as.list(c(state, parameters)), {
    dM1 <- tau * (-M1 + alpha1 / (1 + P2^m))
    dM2 <- tau * (-M2 + alpha2 / (1 + P3^m))
    dM3 <- tau * (-M3 + alpha3 / (1 + P1^m))

    dP1 <- tau * (beta1 * M1 - gamma1 * P1)
    dP2 <- tau * (beta2 * M2 - gamma2 * P2)
    dP3 <- tau * (beta3 * M3 - gamma3 * P3)

    c(M1 = dM1, M2 = dM2, M3 = dM3, P1 = dP1, P2 = dP2, P3 = dP3)
  })
}

repressilator_ode <- function(t, state, parameters) {
  list(repressilator_derivatives(state, parameters))
}
