########################## Esercizio 5 #########################

palindroma<-function(string){
  array<-unlist(strsplit(string,""))
  iter<-floor(length(array)/2)
  for(i in 1:iter){
    if(array[iter]!=array[length(array)-iter+1]){
      cat('La parola',string,'non è palindroma!')
      return(invisible())
    }
  }
  cat('La parola',string,'è palindroma!')
  return(invisible())
}
