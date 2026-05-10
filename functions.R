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