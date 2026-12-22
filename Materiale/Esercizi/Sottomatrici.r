

# Sottomatrici -----------------------------------------------------------


sumArray<-function(array){
  out<-0
  for(i in 1:length(array)){
    out<-out+array[i]
  }
  return(out)
}


sottomatrici<-function(matrix){
  
  if(nrow(matrix)!=ncol(matrix)){
    cat("Matrice non valida!")
    return(invisible())
  }
  
  list_pos<-list()
  list_neutral<-list()
  list_neg<-list()
  contpos<-0
  contneg<-0
  contneut<-0
  for(i in 1:(ncol(matrix)-1)){
    for(j in 1:(nrow(matrix)-1)){
      mat_temp<-matrix[i:(i+1),j:(j+1)]
      
      if(sumArray(mat_temp)==0){
        contneut<-contneut+1
        list_neutral[[contneut]]<-mat_temp
      }
      
      if(sumArray(mat_temp)>0){
        contpos<-contpos+1
        list_pos[[contpos]]<-mat_temp
      }
      
      if(sumArray(mat_temp)<0){
        contneg<-contneg+1
        list_neg[[contneg]]<-mat_temp
      }
    }
  }
  
  list_out<-list(list_pos,list_neutral,list_neg)
  return(list_out)
}


# Test --------------------------------------------------------------------

# N<-10
# Mat <- matrix(ifelse(runif(N*N)>=0.5,1,-1)*sample(N*N,replace=TRUE),nrow=N,ncol=N)
# sottomatrici(Mat)
