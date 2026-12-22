
########################## Esercizio 6 #########################

sorting<-function(array){
  cont<-1
  while(cont>0){
    cont<-0
    for(i in 1:(length(array)-1)){
      a<-array[i]
      b<-array[i+1]
      if(b<a){
        array[i]<-b
        array[i+1]<-a
        cont<-cont+1
      }
    }
  }
  arrayASC<-array
  arrayDESC<-c()
  for(i in 1:length(arrayASC)){
    arrayDESC[i]<-array[length(arrayASC)-i+1]
  }
  list<-list(arrayASC,arrayDESC)
  return(list)
}
