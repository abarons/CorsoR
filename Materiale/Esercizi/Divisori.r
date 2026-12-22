

# Calcolo Divisori --------------------------------------------------------

divisori <- function(int) {
  if (int <= 0) {
    cat("Numero non valido")
    return(invisible())
  }
  a_calc <- 1:int
  a_out <- c()
  j <- 0
  for (i in 1:int) {
    if ((int %% a_calc[i]) == 0) {
      j <- j + 1
      a_out[j] <- a_calc[i]
    }
  }
  if (all(a_out ==  c(1, int))) {
    cat("Il numero ", int, "è un numero primo\n")
  } else{
    cat("Il numero ", int, "non è un numero primo\n")
  }
  return(a_out)
}


