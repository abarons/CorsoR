######################### Esercizio 2 #########################

maxArray<-function(array){
  max<-array[1]
  for(i in 1:length(array)){
    if(array[i]>max){
      max<-array[i]
    }
  }
  return(max)
}
