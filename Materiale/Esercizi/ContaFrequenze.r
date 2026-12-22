
# Contafrequenze ----------------------------------------------------------

contaFreq <- function(array) {
  mat_out <- matrix(NA, nrow = length(array), ncol = 2)
  colnames(mat_out) <- c("Numero", "Frequenza")
  k <- 0
  while (length(array) > 0) {
    k <- k + 1
    cont <- 0
    index <- c()
    elem <- array[1]
    mat_out[k, 1] <- elem
    for (j in 1:(length(array))) {
      if (elem == array[j]) {
        cont <- cont + 1
        index <- append(index, j)
      }
    }
    mat_out[k, 2] <- cont
    array <- array[-index]
  }
  mat_out <- mat_out[!is.na(mat_out[, 1]), ]
  plot(mat_out,
       type = 'p',
       pch = 20,
       cex = 3)
  return(mat_out)
}

