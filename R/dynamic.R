#' .. content for \description{} (no empty lines) ..
#'
#' .. content for \details{} ..
#'
#' @title
#' @param start
#' @param length
#' @param K
#' @param c
#' @param sd
#' @param per
#' @param dur
#' @return
#' @author Ward Fonteyn
#' @export
dynamic <- function(start, length, K, c, sd, per, dur, rep) {

  ## Change function, see Scheffer et al 2009 in description figure 1
  change <- function(x, # System variable
                     a, # Random term uniform distribution
                     p, # Perturbation stress
                     K = 10, # Carrying capacity
                     c = 1 # Stress
                     ){
    delta <- x*(1-(x/K)) - (c * p)*((x^2)/((x^2)+1)) # perturabtion stress is added
    xnew <- ifelse((x + delta) < 0, 0, x + delta)
    return(xnew)
  }

  a <- runif(length, 0.5, 1) # Uniform random multiplier for stress between 0.5 and 1
  p <- c(rep(0, 0.5*length-1), rep(per, dur), rep(0, 0.5*length-dur+1)) # Add perturbation strength to middle of empty timeseires

  x <- c(start, rep(NA,length-1)) # Initiate time series

  for(i in 2:length(x)){ # Create time series
    if(x[i-1] == 0){
      x[i] <- 0
    } else {
      x[i] <- change(x = x[i-1],
                     a = a[i-1],
                     p = p[i-1],
                     K = K,
                     c = c)
    }
  }

  signal <- x[(0.1*length+1):length] # Cut off first 10 percent to stabilise
  state <- as.factor(c(rep("pre",0.4*length-1),
                       rep("per", dur),
                       "end",
                       rep("post", 0.5*length-dur))) # Store state relative to perturbation
  noise <- rnorm(n = 0.9*length, mean = 0, sd = sd) # Random noise timeseries
  data <- signal + noise # Add noise to signal
  data[data<0] <- 0 # No data below 0

  return(list(system = data.frame(data = data,
                                  signal = signal,
                                  noise = noise,
                                  state = state),
              grid = c(start = start,
                       length = length,
                       K = K,
                       c = c,
                       sd = sd,
                       per = per,
                       dur = dur,
                       rep = rep)))
}
