
# 7 e mezzo ----------------------------------------------------------------

library(crayon)

# Funzioni  ---------------------------------------------------------------

pescaCarta <- function(player,mazzo,deck) {
  cat("\014")
  rowId<-sample(1:nrow(mazzo),1)
  carta<-mazzo[rowId,]
  deck<-rbind(carta,deck)
  cat(player,"ha pescato il",carta$Carta,"di",carta$Seme,"\n")
  cat(player,"ha in mano le seguenti carte\n")
  print(deck,row.names = FALSE)
  cat(bold(cyan("\n",player,"ha un totale di",sum(deck$Punteggio),"punti\n\n")))
  return(deck)
}

endGame<-function(deck,player){
  cat(bold(yellow("La partita è terminata\n")))
  cat(bold(cyan("Carte di",player,"\n")))
  print(deck,row.names=FALSE)
  return(invisible())
}

# Main --------------------------------------------------------------------

setteEmezzo<-function(){
  cat("\014")
path<-file.path(getwd(),"Dataset Per Esercitazioni")
df_mazzo<-read.csv(file.path(path,"CarteNapoletane.csv"),sep=";",stringsAsFactors = FALSE)
df_carteP1<-data.frame()
df_carteCPU<-data.frame()
while(1!=2){
  char<-toupper(readline("E' il tuo turno, vuoi pescare una carta? y/n "))
  if(char=="Y"){
   cat("\014")
   df_carteP1<-pescaCarta("P1",df_mazzo,df_carteP1)
   df_mazzo<-df_mazzo[-as.numeric(row.names(df_carteP1)),]
  }
  if(sum(df_carteP1$Punteggio)>7.5){
    cat("\014")
    endGame(df_carteP1,"P1")
    cat("Hai sballato! Il tuo punteggio di",sum(df_carteP1$Punteggio),"ha superato il massimo di 7.5!\n")
    cat("Hai perso la partita!")
    return(invisible())
  }
  if(char=="N"){
    cat(bold(cyan("\nHai deciso di terminare il turno!\n")))
    Sys.sleep(5)
    cat(bold(yellow("Adesso è il turno della CPU\n\n")))
    Sys.sleep(5)
    cat("\014")
    break()
  }
}
  
while(sum(df_carteCPU$Punteggio)<sum(df_carteP1$Punteggio)){
  df_carteCPU<-pescaCarta("CPU",df_mazzo,df_carteCPU)
  df_mazzo<-df_mazzo[-as.numeric(row.names(df_carteCPU)),]  
  if(sum(df_carteCPU$Punteggio)>7.5){
      cat("\014")
      endGame(df_carteP1,"P1")
      cat("\n")
      endGame(df_carteCPU,"CPU")
      cat("La CPU ha sballato! Il suo punteggio di",sum(df_carteCPU$Punteggio),"ha superato il massimo di 7.5!\n")
      cat("Hai vinto la partita!")
      return(invisible())
    }
    Sys.sleep(5)
}
cat("\014")
endGame(df_carteP1,"P1")
cat("\n")
endGame(df_carteCPU,"CPU")
cat("\nHai perso! La CPU ha totalizzato",sum(df_carteCPU$Punteggio),"punti contro i tuoi",sum(df_carteP1$Punteggio),"punti")
return(invisible())
}
