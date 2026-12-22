
########################## Esercizio 9 #########################

listNames<-function(x){unlist(strsplit(x,split=""))}

chooseDifficulty<-function(number){
  names<-read.csv(paste0(file.path(),"Dataset Per Esercitazioni/NomiItaliani.csv"),stringsAsFactors = FALSE)
  names<-apply(names,1,FUN=listNames)
  
  if(number == 0 ){
    names<-names[lapply(names,FUN=length)<=6]
    output<-names[[sample(length(names),1)]]
  }
  
  if(number == 1 ){
    names<-names[lapply(names,FUN=length)%in% c(7,8,9)]
    output<-names[[sample(length(names),1)]]
  }
  
  if(number == 2 ){
    names<-names[lapply(names,FUN=length)>9]
    output<-names[[sample(length(names),1)]]
  }
  
  return(output)
}

checkChar <- function(name, char, field) {
  exist<-FALSE
  for(i in 1:length(name)){
    if(char==name[i]){
      field[i]<-char
      exist<-TRUE
    }
  }
  return(list(exist,field))
}

checkWin<-function(field){
  for(i in 1:length(field)){
    if(field[i]=="_"){
      return(FALSE)
    }
  }
  return(TRUE)
}

impiccatoGame<-function(){
  cat("\014****** L'IMPICCATO ****** \n\n")
  difficulty<-as.numeric(readline("Inserisci il livello di difficoltà da 0 a 2 ")) 
  name<-chooseDifficulty(difficulty)
  field<-rep("_",length(name))
  life<-6
  iter<-list
  charhist<-c()
  while(life>0){
    
    if(checkWin(field)){
      cat("\n\nComplimenti! Hai vinto la partita. La parola completa è",paste(field,collapse=""),"\n\n")
      return(invisible())
    }
    
    cat("\n\nHai a disposizione",life,"vite\n")
    cat("Hai già provato le seguenti lettere ",charhist)
    char<-readline("\014Inserisci la lettera : ")
    iter<-checkChar(name,char,field)
    if(iter[[1]]==FALSE){
      cat("\n\nNon hai indovinato la lettera, perdi una vita\n\n")
      life<-life-1
      charhist<-unique(append(charhist,char))
      cat(iter[[2]])
    }
    else{
      cat("\n\nHai indovinato la lettera,",char,"\n\n")
      field<-iter[[2]]
      charhist<-unique(append(charhist,char))
      cat(iter[[2]])
    }
  }
  
  return(cat("\n\nHai perso! La parola completa era",paste(name,collapse="")))
}
