

# Fibonacci ---------------------------------------------------------------

fibonacci <- function(n) {
  if (n == 1) {
    return(1)
  }
  if (n == 2) {
    return(c(1, 1))
  }
  
  a_out <- c(1, 1)
  
  for (i in 3:n) {
    a_out[i] <- a_out[i - 1] + a_out[i - 2]
  }
  
  return(a_out)
  
}

