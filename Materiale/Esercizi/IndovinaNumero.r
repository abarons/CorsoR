########################## Esercizio 4 #########################

indovinaNumero<-function(num){
  num<--1
  while(!num %in% c(1,2,3)){
    num<-readline("Inserire un numero compreso tra 1 e 3 : ")
  }
  numpc<-sample(3,1)
  if(num==numpc)
    cat('Vittoria! Il numero scelto dal pc è',numpc)
  else
    cat('Sconfitta! Il numero scelto dal pc è',numpc)
}