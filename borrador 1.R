
# MM1 ---------------------------------------------------------------------



simulate_mm1 <- function(lambda, mu, T_max) {
  
  t <- 0
  N <- 0
  
  next_arrival <- rexp(1, rate = lambda)
  next_departure <- Inf
  
  times <- c(t)
  system_size <- c(N)
  
  while (t < T_max) {
    
    if (next_arrival < next_departure) {
      
      # Arrival
      t <- next_arrival
      N <- N + 1
      
      next_arrival <- t + rexp(1, rate = lambda)
      
      if (N == 1) {
        next_departure <- t + rexp(1, rate = mu)
      }
      
    } else {
      
      # Departure
      t <- next_departure
      N <- N - 1
      
      if (N > 0) {
        next_departure <- t + rexp(1, rate = mu)
      } else {
        next_departure <- Inf
      }
    }
    
    times <- c(times, t)
    system_size <- c(system_size, N)
  }
  
  data.frame(
    time = times,
    customers = system_size
  )
}

sim <- simulate_mm1(1,2,50)


library(plotly)

plot_ly(
  data = sim,
  x = ~time,
  y = ~customers,
  type = "scatter",
  mode = "lines",
  line = list(shape = "hv")   # clave para efecto escalón
) %>%
  layout(
    title = "Simulación M/M/1",
    xaxis = list(title = "Tiempo"),
    yaxis = list(title = "Clientes en el sistema")
  )


lambda <- 1
mu <- 2
L_theoretical <- lambda / (mu - lambda)

plot_ly() %>%
  
  add_trace(
    data = sim,
    x = ~time,
    y = ~customers,
    type = "scatter",
    mode = "lines",
    line = list(shape = "hv"),
    name = "Simulación"
  ) %>%
  
  add_lines(
    x = sim$time,
    y = rep(L_theoretical, length(sim$time)),
    name = "Promedio teórico",
    line = list(dash = "dash")
  ) %>%
  
  layout(
    title = "Simulación M/M/1 vs Teoría",
    xaxis = list(title = "Tiempo"),
    yaxis = list(title = "Clientes")
  )


calc_L(sim)

sim$avg_L <- cumsum(c(0, diff(sim$time) * sim$customers[-nrow(sim)])) / sim$time

plot_ly() %>%
  add_lines(x = sim$time, y = sim$avg_L, name = "Promedio acumulado") %>%
  add_lines(x = sim$time, y = rep(1, nrow(sim)), name = "Teórico", line = list(dash = "dash"))


# MMs ---------------------------------------------------------------------


simulate_mms <- function(lambda, mu, s, T_max) {
  
  t <- 0
  N <- 0
  
  next_arrival <- rexp(1, rate = lambda)
  next_departure <- Inf
  
  times <- c(t)
  system_size <- c(N)
  
  while (t < T_max) {
    
    if (next_arrival < next_departure) {
      
      # Llegada
      t <- next_arrival
      N <- N + 1
      
      next_arrival <- t + rexp(1, rate = lambda)
      
    } else {
      
      # Salida
      t <- next_departure
      N <- N - 1
    }
    
    # Actualizar próxima salida
    if (N > 0) {
      busy_servers <- min(N, s)
      next_departure <- t + rexp(1, rate = busy_servers * mu)
    } else {
      next_departure <- Inf
    }
    
    times <- c(times, t)
    system_size <- c(system_size, N)
  }
  
  data.frame(
    time = times,
    customers = system_size
  )
}


simulate_mms <- function(lambda, mu, s, T_max) {
  
  t <- 0
  N <- 0
  
  next_arrival <- rexp(1, rate = lambda)
  next_departure <- Inf
  
  times <- c(t)
  system_size <- c(N)
  
  while (t < T_max) {
    
    if (next_arrival < next_departure) {
      
      # Llegada
      t <- next_arrival
      N <- N + 1
      
      next_arrival <- t + rexp(1, rate = lambda)
      
    } else {
      
      # Salida
      t <- next_departure
      N <- N - 1
    }
    
    # Actualizar próxima salida
    if (N > 0) {
      busy_servers <- min(N, s)
      next_departure <- t + rexp(1, rate = busy_servers * mu)
    } else {
      next_departure <- Inf
    }
    
    times <- c(times, t)
    system_size <- c(system_size, N)
  }
  
  data.frame(
    time = times,
    customers = system_size
  )
}


set.seed(123)

sim_mms <- simulate_mms(
  lambda = 4,
  mu = 2,
  s = 3,
  T_max = 50
)

head(sim_mms)


library(plotly)

plot_ly(
  data = sim_mms,
  x = ~time,
  y = ~customers,
  type = "scatter",
  mode = "lines",
  line = list(shape = "hv"),
  name = "M/M/s"
) %>%
  layout(
    title = "Simulación M/M/s",
    xaxis = list(title = "Tiempo"),
    yaxis = list(title = "Clientes en el sistema")
  )


theoretical_L_mms <- function(lambda, mu, s) {
  
  rho <- lambda / (s * mu)
  
  if (rho >= 1) {
    return(Inf)
  }
  
  a <- lambda / mu
  
  sum_terms <- sum(sapply(0:(s - 1), function(n) {
    a^n / factorial(n)
  }))
  
  last_term <- (a^s / factorial(s)) * (1 / (1 - rho))
  
  P0 <- 1 / (sum_terms + last_term)
  
  Lq <- P0 * (a^s / factorial(s)) * rho / (1 - rho)^2
  
  L <- Lq + a
  
  return(L)
}


lambda <- 4
mu <- 2
s <- 3
T_max <- 50

set.seed(123)

sim_mms <- simulate_mms(lambda, mu, s, T_max)

L_theoretical <- theoretical_L_mms(lambda, mu, s)

L_theoretical


dt <- diff(sim_mms$time)

area <- sim_mms$customers[-nrow(sim_mms)] * dt

sim_mms$avg_L <- c(0, cumsum(area) / sim_mms$time[-1])

library(plotly)

plot_ly() %>%
  add_trace(
    data = sim_mms,
    x = ~time,
    y = ~customers,
    type = "scatter",
    mode = "lines",
    line = list(shape = "hv"),
    name = "Clientes en sistema"
  ) %>%
  add_lines(
    x = sim_mms$time,
    y = rep(L_theoretical, nrow(sim_mms)),
    name = "Promedio teórico",
    line = list(dash = "dash")
  ) %>%
  layout(
    title = "Simulación M/M/s vs Teoría",
    xaxis = list(title = "Tiempo"),
    yaxis = list(title = "Clientes")
  )


plot_ly() %>%
  add_lines(
    data = sim_mms,
    x = ~time,
    y = ~avg_L,
    name = "Promedio acumulado"
  ) %>%
  add_lines(
    x = sim_mms$time,
    y = rep(L_theoretical, nrow(sim_mms)),
    name = "Teórico",
    line = list(dash = "dash")
  ) %>%
  layout(
    title = "Promedio acumulado M/M/s vs Teoría",
    xaxis = list(title = "Tiempo"),
    yaxis = list(title = "Promedio de clientes")
  )



# MM1K --------------------------------------------------------------------

simulate_mm1k <- function(lambda, mu, K, T_max) {
  
  t <- 0
  N <- 0
  lost <- 0
  
  next_arrival <- rexp(1, rate = lambda)
  next_departure <- Inf
  
  times <- c(t)
  system_size <- c(N)
  lost_customers <- c(lost)
  
  while (t < T_max) {
    
    if (next_arrival < next_departure) {
      
      # Arrival
      t <- next_arrival
      
      if (N < K) {
        N <- N + 1
        
        if (N == 1) {
          next_departure <- t + rexp(1, rate = mu)
        }
        
      } else {
        lost <- lost + 1
      }
      
      next_arrival <- t + rexp(1, rate = lambda)
      
    } else {
      
      # Departure
      t <- next_departure
      N <- N - 1
      
      if (N > 0) {
        next_departure <- t + rexp(1, rate = mu)
      } else {
        next_departure <- Inf
      }
    }
    
    times <- c(times, t)
    system_size <- c(system_size, N)
    lost_customers <- c(lost_customers, lost)
  }
  
  data.frame(
    time = times,
    customers = system_size,
    lost = lost_customers
  )
}

set.seed(123)

sim_mm1k <- simulate_mm1k(
  lambda = 1,
  mu = 2,
  K = 5,
  T_max = 50
)

head(sim_mm1k)


library(plotly)

plot_ly(
  data = sim_mm1k,
  x = ~time,
  y = ~customers,
  type = "scatter",
  mode = "lines",
  line = list(shape = "hv"),
  name = "Clientes en sistema"
) %>%
  layout(
    title = "Simulación M/M/1/K",
    xaxis = list(title = "Tiempo"),
    yaxis = list(title = "Clientes")
  )


theoretical_L_mm1k <- function(lambda, mu, K) {
  
  rho <- lambda / mu
  
  if (rho == 1) {
    L <- K / 2
  } else {
    L <- (rho * (1 - (K + 1)*rho^K + K*rho^(K + 1))) /
      ((1 - rho) * (1 - rho^(K + 1)))
  }
  
  return(L)
}


calc_avg_L <- function(sim) {
  
  dt <- diff(sim$time)
  area <- sim$customers[-nrow(sim)] * dt
  
  avg_L <- c(0, cumsum(area) / sim$time[-1])
  
  sim$avg_L <- avg_L
  
  return(sim)
}



lambda <- 1.25
mu <- 1
K <- 5
T_max <- 50

set.seed(123)

sim <- simulate_mm1k(lambda, mu, K, T_max)

sim <- calc_avg_L(sim)

L_theoretical <- theoretical_L_mm1k(lambda, mu, K)

L_theoretical


library(plotly)

plot_ly() %>%
  add_trace(
    data = sim,
    x = ~time,
    y = ~customers,
    type = "scatter",
    mode = "lines",
    line = list(shape = "hv"),
    name = "Clientes"
  ) %>%
  add_lines(
    x = sim$time,
    y = rep(L_theoretical, nrow(sim)),
    name = "Teórico",
    line = list(dash = "dash")
  ) %>%
  layout(
    title = "M/M/1/K - Clientes vs Teoría",
    xaxis = list(title = "Tiempo"),
    yaxis = list(title = "Clientes")
  )


plot_ly() %>%
  add_lines(
    data = sim,
    x = ~time,
    y = ~avg_L,
    name = "Promedio acumulado"
  ) %>%
  add_lines(
    x = sim$time,
    y = rep(L_theoretical, nrow(sim)),
    name = "Teórico",
    line = list(dash = "dash")
  ) %>%
  layout(
    title = "M/M/1/K - Promedio acumulado vs Teoría",
    xaxis = list(title = "Tiempo"),
    yaxis = list(title = "Promedio de clientes")
  )


# MMsK --------------------------------------------------------------------

simulate_mmsk <- function(lambda, mu, s, K, T_max) {
  
  t <- 0
  N <- 0
  lost <- 0
  
  next_arrival <- rexp(1, rate = lambda)
  next_departure <- Inf
  
  times <- c(t)
  system_size <- c(N)
  lost_customers <- c(lost)
  
  while (t < T_max) {
    
    if (next_arrival < next_departure) {
      
      # Arrival
      t <- next_arrival
      
      if (N < K) {
        N <- N + 1
      } else {
        lost <- lost + 1
      }
      
      next_arrival <- t + rexp(1, rate = lambda)
      
    } else {
      
      # Departure
      t <- next_departure
      N <- N - 1
    }
    
    # Update next departure
    if (N > 0) {
      busy_servers <- min(N, s)
      next_departure <- t + rexp(1, rate = busy_servers * mu)
    } else {
      next_departure <- Inf
    }
    
    times <- c(times, t)
    system_size <- c(system_size, N)
    lost_customers <- c(lost_customers, lost)
  }
  
  data.frame(
    time = times,
    customers = system_size,
    lost = lost_customers
  )
}

theoretical_L_mmsk <- function(lambda, mu, s, K) {
  
  a <- lambda / mu
  
  weights <- numeric(K + 1)
  
  for (n in 0:K) {
    
    if (n < s) {
      weights[n + 1] <- a^n / factorial(n)
    } else {
      weights[n + 1] <- a^n / (factorial(s) * s^(n - s))
    }
  }
  
  P0 <- 1 / sum(weights)
  Pn <- P0 * weights
  
  L <- sum((0:K) * Pn)
  
  return(L)
}


calc_avg_L <- function(sim) {
  
  dt <- diff(sim$time)
  area <- sim$customers[-nrow(sim)] * dt
  
  avg_L <- c(0, cumsum(area) / sim$time[-1])
  
  sim$avg_L <- avg_L
  
  return(sim)
}

lambda <- 4
mu <- 2
s <- 3
K <- 5
T_max <- 50

set.seed(123)

sim <- simulate_mmsk(lambda, mu, s, K, T_max)

sim <- calc_avg_L(sim)

L_theoretical <- theoretical_L_mmsk(lambda, mu, s, K)

L_theoretical



library(plotly)

plot_ly() %>%
  add_trace(
    data = sim,
    x = ~time,
    y = ~customers,
    type = "scatter",
    mode = "lines",
    line = list(shape = "hv"),
    name = "Clientes"
  ) %>%
  add_lines(
    x = sim$time,
    y = rep(L_theoretical, nrow(sim)),
    name = "Teórico",
    line = list(dash = "dash")
  ) %>%
  layout(
    title = "M/M/s/K - Clientes vs Teoría",
    xaxis = list(title = "Tiempo"),
    yaxis = list(title = "Clientes")
  )


plot_ly() %>%
  add_lines(
    data = sim,
    x = ~time,
    y = ~avg_L,
    name = "Promedio acumulado"
  ) %>%
  add_lines(
    x = sim$time,
    y = rep(L_theoretical, nrow(sim)),
    name = "Teórico",
    line = list(dash = "dash")
  ) %>%
  layout(
    title = "M/M/s/K - Promedio acumulado vs Teoría",
    xaxis = list(title = "Tiempo"),
    yaxis = list(title = "Promedio de clientes")
  )
gc()
