
########################## Esercizio 8 #########################

checkWin_Row<-function(field){
  for(i in 1:3){
    score<-0
    for(j in 1:3){
      score<-score+field[i,j]
      if(score==3)
        return("P1")
      if(score==-3)
        return("P2")
    }
  }
  return("No Win")
}


checkWin_Col<-function(field){
  for(j in 1:3){
    score<-0
    for(i in 1:3){
      score<-score+field[i,j]
      if(score==3)
        return("P1")
      if(score==-3)
        return("P2")
    }
  }
  return("No Win")
}

checkWin_Diag<-function(field){
  score<-field[1,1]+field[2,2]+field[3,3]
  score2<-field[1,3]+field[2,2]+field[3,1]
  if(score==3 || score2==3)
    return("P1")
  if(score==-3 || score2==-3)
    return("P2")
  else
    return("No Win")
}

trisGame<-function(){
  cat("\014 ****** TRIS GAME ****** \n")
  mat.Field<-matrix(0,nrow=3,ncol=3)
  turn<-rep(c(2,1),4)
  print.table(mat.Field)
  row<-as.numeric(readline("Player 1 : inserisci la mossa in riga "))
  col<-as.numeric(readline("Player 1 : inserisci la mossa in colonna "))
  mat.Field[row,col]<- +1
  
  for(cont in 2:9){
    player<-turn[cont-1]
    check<-TRUE
    while(check==TRUE){
      cat("\n\n Turno del Player ",player,"\n")
      print.table(mat.Field)
      row<-as.numeric(readline("inserisci la mossa in riga "))
      col<-as.numeric(readline("Inserisci la mossa in colonna "))
      if(mat.Field[row,col]!=0)
        cat("Mossa errata! E' già presente il valore sul terreno, ripetere l'inserimento")
      else
        check<-FALSE
    }
    if(player==2)
      mat.Field[row,col]<- -1
    else
      mat.Field[row,col]<- +1
    
    if(checkWin_Row(mat.Field)=="P1" | checkWin_Col(mat.Field)=="P1" | checkWin_Diag(mat.Field)=="P1"){
      print.table(mat.Field)
      cat("\n")
      return("Il Player 1 ha vinto!")
    }
    if(checkWin_Row(mat.Field)=="P2" | checkWin_Col(mat.Field)=="P2" | checkWin_Diag(mat.Field)=="P2"){
      print.table(mat.Field)
      cat("\n")
      return("Il Player 2 ha vinto!")
    }
  }
  print.table(mat.Field)  
  return("La partita è finita in parità!")
}
