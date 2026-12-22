
########################## Esercizio 10 #########################

calcoloNome<-function(string){
  a.vocali<-c("A","E","I","O","U")
  a.consonanti<-c("B","C","D","F","G","H","J","K","L","M","N","P","Q","R","S","T","V","W","Y","Z","X")
  a.nome<-toupper(unlist(strsplit(string,"")))
  a.consonanti<-a.nome[a.nome %in% a.consonanti]
  a.vocali<-a.nome[a.nome %in% a.vocali]
  
  if(length(a.consonanti)>3){
    output<-paste0(a.consonanti[c(1,2,4)],collapse="")
    return(output)
  }
  
  if(length(a.consonanti)==3){
    output<-paste0(a.consonanti[c(1,2,3)],collapse="")
    return(output)
  }
  
  if(length(a.consonanti)<3){
    output<-paste0(head(c(a.consonanti,a.vocali,rep("X",3)),3),collapse="")
    return(output)
  }
}

calcoloCognome<-function(string){
  a.vocali<-c("A","E","I","O","U")
  a.consonanti<-c("B","C","D","F","G","H","J","K","L","M","N","P","Q","R","S","T","V","W","Y","Z","X")
  a.cognome<-toupper(unlist(strsplit(string,"")))
  a.consonanti<-a.cognome[a.cognome %in% a.consonanti]
  a.vocali<-a.cognome[a.cognome %in% a.vocali]
  
  if(length(a.consonanti)>=3){
    output<-paste0(a.consonanti[c(1,2,3)],collapse="")
    return(output)
  }
  
  if(length(a.consonanti)<3){
    output<-paste0(head(c(a.consonanti,a.vocali,rep("X",3)),3),collapse="")
    return(output)
  }
}

calcoloNascitaSesso<-function(string,string2){
  data<-unlist(strsplit(string,"|",fixed=TRUE))
  sesso<-toupper(string2)
  anno<-paste0(tail(unlist(strsplit(data[3],"")),2),collapse="")
  df.TranscodificaMesi<-read.csv(file.path(getwd(),"Dataset Per Esercitazioni\\TranscodificaMesiCodiceFiscale.csv"),sep=";",stringsAsFactors = FALSE)
  mese<-df.TranscodificaMesi[df.TranscodificaMesi$NumeroMese == as.numeric(data[2]),3]
  giorno<-as.numeric(data[1])
  
  if(sesso=="F"){
    giorno<-giorno+40
  }
  
  if(giorno<10){
    giorno<-paste0(0,giorno)  
  }
  
  output<-paste0(anno,mese,giorno)
  return(output)  
}

calcoloCodiceCatastale<-function(string){
  comune<-toupper(string)
  df.Comuni<-read.csv(file.path(getwd(),"Dataset Per Esercitazioni\\ElencoCodiciStatisticiComuniItaliani.csv"),sep=";",stringsAsFactors = FALSE)
  output<-df.Comuni[toupper(df.Comuni$Comune)==comune,2]
  return(output)
}

calcoloCIN<-function(string){
  a.pari<-seq(0,14,by=2)
  a.dispari<-seq(1,15,by=2)
  a.codice<-unlist(strsplit(string,""))
  df.codicepari<-data.frame(Carattere=a.codice[a.pari])
  df.codicedispari<-data.frame(Carattere=a.codice[a.dispari])
  
  df.PariCIN<-read.csv(file.path(getwd(),"Dataset Per Esercitazioni\\TranscodificaPariCIN.csv"),sep=";",stringsAsFactors = FALSE)
  df.DispariCIN<-read.csv(file.path(getwd(),"Dataset Per Esercitazioni\\TranscodificaDispariCIN.csv"),sep=";",stringsAsFactors = FALSE)
  df.RestoCIN<-read.csv(file.path(getwd(),"Dataset Per Esercitazioni\\TranscodificaRestoCIN.csv"),sep=";",stringsAsFactors = FALSE)
  
  df.TransPariCIN<-merge(df.codicepari,df.PariCIN,by="Carattere")
  df.TransDispariCIN<-merge(df.codicedispari,df.DispariCIN,by="Carattere")
  resto<-(sum(df.TransDispariCIN$Valore)+sum(df.TransPariCIN$Valore))%%26
  
  CIN<-df.RestoCIN[df.RestoCIN$Cifra==resto,2]
  return(CIN)
}


calcoloCF<-function(){
  cat("\014********** CALCOLO CODICE FISCALE **********\n\n")
  nome<-readline("Inserisci il tuo nome ")
  cognome<-readline("Inserisci il tuo cognome ") 
  sesso<-readline("Inserisci il tuo sesso (M o F) ")
  datanascita<-readline("Inserisci la tua data di nascita in formato gg|mm|aaaa ")
  comune<-readline("Inserisci il comune di nascita ")
  
  codcognome<-calcoloCognome(cognome)
  codnome<-calcoloNome(nome)
  codnascita<-calcoloNascitaSesso(datanascita,sesso)
  codcomune<-calcoloCodiceCatastale(comune)
  
  output_step1<-paste0(codcognome,codnome,codnascita,codcomune)
  CIN<-calcoloCIN(output_step1)
  
  output<-paste0(output_step1,CIN)
  cat("Il tuo codice fiscale è ",output,"\n\n")
  return(invisible())
}
