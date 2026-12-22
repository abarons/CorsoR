

# Ottimizza La Procedura --------------------------------------------------

df_dataset<-read.csv(file.path(getwd(),"\\Dataset Per Esercitazioni\\SellQuantity.csv"),sep=",",stringsAsFactors = FALSE)


loserProcedure<-function(){
  for(i in 1:nrow(df_dataset)){
    totale<-0
    for(j in 2:ncol(df_dataset)){
      totale<-totale+df_dataset[i,j]
    }
    df_dataset$Totale[i]<-totale
    cat("Iterazione numero",i,"\n")
  }
}
  
powerProcedure<-function(){  
  mat_dataset<-as.matrix(df_dataset[,2:ncol(df_dataset)])
  rownames(mat_dataset)<-df_dataset$Product
  totale<-c()
  for(i in 1:nrow(mat_dataset)){
    totale[i]<-0
    for(j in 1:ncol(mat_dataset)){
      totale[i]<-totale[i]+mat_dataset[i,j]
    }
    cat("Iterazione numero",i,"\n")
  }
}

superPowerProcedure<-function(){
  totale2<-apply(df_dataset[,2:ncol(df_dataset)],1,sum)
}

megaPowerProcedure<-function(){
  totale3<-rowSums(df_dataset[,2:ncol(df_dataset)])
}
