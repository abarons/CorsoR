

# Classifica Campionato ---------------------------------------------------


classificaCampionato<-function(file){
  filepath<-file.choose()
  df_Input<-read.csv(filepath,sep=";",stringsAsFactors = FALSE)
  
  df_Input$PuntiCasa<-ifelse(df_Input$GolCasa==df_Input$GolTrasferta,1
                             ,ifelse(df_Input$GolCasa>df_Input$GolTrasferta,3,0))
  
  df_Input$PuntiTrasferta<-ifelse(df_Input$GolTrasferta==df_Input$GolCasa,1
                                  ,ifelse(df_Input$GolTrasferta>df_Input$GolCasa,3,0))
  
  list_casa<-split(df_Input,f=factor(df_Input$Casa,ordered = TRUE))
  list_trasferta<-split(df_Input,f=factor(df_Input$Trasferta,ordered = TRUE))
  df_Casa<-data.frame(matrix(NA,nrow=length(list_casa),ncol=2))
  df_Trasferta<-data.frame(matrix(NA,nrow=length(list_trasferta),ncol=2))
  colnames(df_Casa)<-c("Team","Punti")
  colnames(df_Trasferta)<-c("Team","Punti")
  
  for(i in 1:length(list_casa)){
    df_Casa[i,1]<-names(list_casa)[i]
    df_Casa[i,2]<-sum(list_casa[[i]]$PuntiCasa)
    df_Trasferta[i,1]<-names(list_trasferta)[i]
    df_Trasferta[i,2]<-sum(list_trasferta[[i]]$PuntiTrasferta)
  }
  
  df_Output<-data.frame(Team=df_Casa$Team,PuntiTotali=df_Casa$Punti+df_Trasferta$Punti)
  df_Output<-df_Output[order(df_Output$PuntiTotali,decreasing = TRUE),]
  rownames(df_Output)<-NULL
  
  return(df_Output)
  
}

