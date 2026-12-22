

# Anagramma ---------------------------------------------------------------

anagramma <- function(string1, string2) {
  a_alphabet <- unlist(strsplit(rawToChar(as.raw(c(
    97:122
  ))), ""))
  a_word1 <- unlist(strsplit(string1, ""))
  a_word2 <- unlist(strsplit(string2, ""))
  if (length(a_word1) != length(a_word2)) {
    cat("Le parole non sono anagrammi")
    return(invisible())
  }
  a_cont1 <- rep(0, 26)
  a_cont2 <- rep(0, 26)
  for (i in 1:length(a_word1)) {
    for (j in 1:length(a_alphabet)) {
      if (a_word1[i] == a_alphabet[j]) {
        a_cont1[j] <- a_cont1[j] + 1
        break()
      }
    }
    for (j in 1:length(a_alphabet)) {
      if (a_word2[i] == a_alphabet[j]) {
        a_cont2[j] <- a_cont2[j] + 1
        break()
      }
    }
  }
  if (identical(a_cont1, a_cont2)) {
    return(cat("Le parole sono anagrammi"))
  } else{
    return(cat("Le parole non sono anagrammi"))
  }
}








