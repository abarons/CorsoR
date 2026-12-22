########################## Esercizio 7 #########################

findMax<-function(array){
  ind<-1
  max<-array[1]
  for(i in 1:(length(array)-1)){
    a<-array[i]
    if(a>max){
      ind<-i
      max<-a
    }
  }
  return(ind)
}


contaOccorrenze<-function(string){
  array<-tolower(unlist(strsplit(string,"")))
  alfabeto<-c("a","b","c","d","e","f","g","h","i","l","m","n","o","p","q","r","s","t","u","v","z")
  cont<-matrix(0,nrow=1,ncol=21)
  for(i in 1:length(array)){
    for(j in 1:length(alfabeto)){
      if(array[i]==alfabeto[j]){
        cont[j]<-cont[j]+1
        break()
      }
    }
  }
  max<-maxArray(cont)
  lettera<-alfabeto[findMax(cont)]
  list<-list(max,lettera)
  return(list)
}