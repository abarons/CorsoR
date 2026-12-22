########################## Esercizio 3 #########################

cercaElemento<-function(array,num){
  for(i in 1:length(array)){
    if(array[i]==num){
      cat('Trovato il numero',num,'in posizione',i)
      return(invisible())
    }
  }
  cat('Il numero',num,'non è stato trovato.')
}