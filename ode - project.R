# Parameters
beta0 <- 0.3
gamma <- 0.1
k <- 0.05
N <- 1



# Time settings
t_max <- 100
h <- 0.1
t <- seq(0, t_max, by = h)

# Initial conditions
S0 <- 0.99
I0 <- 0.01
R0 <- 0

# ---------- Classical SIR ----------
S <- S0
I <- I0
R <- R0

S_c <- c()
I_c <- c()
R_c <- c()

for (time in t) {
  dS <- -beta0 * S * I
  dI <- beta0 * S * I - gamma * I
  dR <- gamma * I
  
  S <- S + h * dS
  I <- I + h * dI
  R <- R + h * dR
  
  S_c <- c(S_c, S)
  I_c <- c(I_c, I)
  R_c <- c(R_c, R)
}

# ---------- Modified SIR ----------
S <- S0
I <- I0
R <- R0

S_m <- c()
I_m <- c()
R_m <- c()

for (time in t) {
  beta <- beta0 * exp(-k * time)
  
  dS <- -beta * S * I
  dI <- beta * S * I - gamma * I
  dR <- gamma * I
  
  S <- S + h * dS
  I <- I + h * dI
  R <- R + h * dR
  
  S_m <- c(S_m, S)
  I_m <- c(I_m, I)
  R_m <- c(R_m, R)
}

# ---------- Plot: Comparison ----------
plot(t, I_c, type = "l", lwd = 2,
     xlab = "Time", ylab = "Infected Population",
     main = "Comparison of Infected Population")

lines(t, I_m, lwd = 2, lty = 2)

legend("topright",
       legend = c("Classical Model", "Modified Model"),
       lwd = 2,
       lty = c(1, 2))

