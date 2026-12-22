

# Battaglia Navale --------------------------------------------------------


library(sqldf)
library(crayon)

# Funzioni ----------------------------------------------------------------

#Controlla se ci sono almeno n puntinave consecutivi per formare la nave
checkN <- function(n, array) {
  a_index <- c()
  cont <- 0
  i <- 1
  for (i in 1:length(array)) {
    if (array[i] == 1) {
      cont <- cont + 1
      a_index <- append(a_index, i)
    }
    
    if (cont == n) {
      return(a_index)
    }
    
    if (array[i] != 1) {
      cont <- 0
      a_index <- c()
    }
  }
  
  if (cont < n) {
    return(NULL)
  } else{
    return(a_index)
  }
}

#Elimina dalla lista righe/colonne che non hanno almeno n puntinave consecutivi
delList <- function(list) {
  a_index <- c()
  for (i in 1:length(list)) {
    names(list)[i] <- i
    if (is.null(list[[i]])) {
      a_index <- append(a_index, i)
    }
  }
  list[a_index] <- NULL
  return(list)
}

#Crea una nave sulla base dei puntinave
createShip <- function(array, n) {
  a_output <- rep(0, n)
  a_output[array] <- 1
  return(a_output)
}


#Aggiorna la matrice gioco inserendo 1 nave per riga o per colonna in base ad n punti nave
#Se rowcol = 1 allora inserisce per riga, altrimenti per colonna
updateBoardShip <- function(board, simulations, pointship, rowcol) {
  for (i in 1:length(rowcol)) {
    ship <-
      apply(
        simulations,
        rowcol[i],
        FUN = function(x) {
          checkN(pointship, x)
        }
      )
    ship <- delList(ship)
    ship <- ship[1]
    
    if (rowcol[i] == 1) {
      simulations <- simulations[-as.numeric(names(ship)), ]
    } else{
      simulations <- simulations[, -as.numeric(names(ship))]
    }
    
    board[as.numeric(names(ship)), ] <-
      createShip(unlist(ship), nrow(board))
    
  }
  return(board)
}

#Verifica se la matrice gioco è consistente (ossia se non ci sono puntinave coincidenti)
checkConsistency <- function(board, n) {
  if (sum(board) != n * 2) {
    return(NULL)
  } else{
    return(board)
  }
}

#Mostra la posizione delle nave in formato 1/0
showBoard <- function(board) {
  board[board == "*" | board == "O"] <- 0
  board[board == "X"] <- 1
  board <- apply(board, c(1, 2), as.numeric)
  return(board)
}

#Verifica se i due campi sono perfettamente uguali (ossia se ho colpito tutte le navi della CPU)
checkWin <- function(board, boardCPU) {
  board <- showBoard(board)
  boardCPU <- showBoard(boardCPU)
  if (identical(board, boardCPU)) {
    return(TRUE)
  } else{
    return(FALSE)
  }
}


#Verifica se ci sono navi affondate
checkDropShip <- function(board, shipindex) {
  board[board == "*" | board == "O"] <- 0
  board[board == "X"] <- 1
  board <- apply(board, c(1, 2), as.numeric)
  board <- data.frame(which(board == 1, arr.ind = T))
  df_check <- sqldf(
    "
                  SELECT B.Row
                         ,B.Col
                         ,A.Ship
                  FROM shipindex A
                  LEFT JOIN board B
                    ON A.Row = B.Row
                    AND A.Col = B.Col
                  ORDER BY A.Ship
    "
  )
  list_ship <- split(df_check, f = factor(df_check$ship))
  lapply(list_ship, function(x) {
    if (nrow(na.omit(x)) == nrow(x))
      cat(bold(cyan(
        "La nave", unique(x$ship), "e' stata affondata!\n"
      )))
  })
  return(invisible())
}



#Crea la matrice di gioco, considerando navi,puntinave e consistenza
initGame <- function() {
  #Simula una matrice di gioco
  mat_simulationships <- matrix(ifelse(runif(7 * 7, 0, 1) >= 0.3, 0, 1), 7, 7)
  mat_board <- matrix(0, 7, 7)
  
  #2 Navi con 1 puntonave
  mat_board_1 <-
    updateBoardShip(mat_board, mat_simulationships, 1, sample(2, 2, replace = T))
  mat_board_1 <- checkConsistency(mat_board_1, 1)
  if (!is.null(mat_board_1)) {
    mat_index_1 <- cbind(which(mat_board_1 == 1, arr.ind = T), ship = c(1, 2))
    mat_index_1 <- mat_index_1[order(mat_index_1[, 1]), ]
  }
  
  #2 Navi con 2 puntinave
  mat_board_2 <-
    updateBoardShip(mat_board, mat_simulationships, 2, sample(2, 2, replace = T))
  mat_board_2 <- checkConsistency(mat_board_2, 2)
  if (!is.null(mat_board_2)) {
    mat_index_2 <-
      cbind(which(mat_board_2 == 1, arr.ind = T), ship = c(3, 3, 4, 4))
    mat_index_2 <- mat_index_2[order(mat_index_2[, 1]), ]
  }
  
  #2 Navi con 3 puntinave
  mat_board_3 <-
    updateBoardShip(mat_board, mat_simulationships, 3, sample(2, 2, replace = T))
  mat_board_3 <- checkConsistency(mat_board_3, 3)
  if (!is.null(mat_board_3)) {
    mat_index_3 <-
      cbind(which(mat_board_3 == 1, arr.ind = T), ship = c(5, 5, 5, 6, 6, 6))
    mat_index_3 <- mat_index_3[order(mat_index_3[, 1]), ]
  }
  
  #Inserisco all'interno di un'unica matrice gioco le navi
  mat_board <- mat_board_1 + mat_board_2 + mat_board_3
  
  #Controlla se non ci sono navi coincidenti, altrimenti effettua una nuova simulazione
  if (sum(unique(as.numeric(mat_board))) != 1) {
    initGame()
  } else{
    return(list(mat_board, data.frame(
      rbind(mat_index_1, mat_index_2, mat_index_3)
    )))
  }
}


# MAIN --------------------------------------------------------------------

battleShip <- function() {
  cat("\014")
  list_board <- NULL
  while (is.null(list_board)) {
    list_board <- tryCatch(
      initGame(),
      error = function(e) {
        NULL
      }
    )
  }
  mat_board <- list_board[[1]]
  df_indship <- list_board[[2]]
  mat_board[mat_board == 0] <- "*"
  mat_board[mat_board == 1] <- "X"
  mat_board_P1 <- matrix("*", 7, 7)
  life <- 25
  while (life > 0) {
    checkDropShip(mat_board_P1, df_indship)
    print.table(mat_board_P1)
    row <- NA
    column <- NA
    while (is.na(row)) {
      row <- as.numeric(readline("Inserisci la coordinata di riga: "))
    }
    while (is.na(column)) {
      column <- as.numeric(readline("Inserisci la coordinata di colonna: "))
    }
    if (mat_board[row, column] == "X") {
      cat(bold(
        yellow(
          "\nHai colpito la nave nemica!\nTi rimangono",
          life,
          "vite\n"
        )
      ))
      mat_board_P1[row, column] <- "X"
    } else{
      life <- life - 1
      cat("\nHai colpito a vuoto!\nTi rimangono", life, "vite\n")
      mat_board_P1[row, column] <- "O"
    }
    if (checkWin(mat_board_P1, mat_board)) {
      cat(bold(
        green("Hai vinto la partita! Hai affondato tutte le navi!\n")
      ))
      print.table(mat_board)
      return(invisible())
    }
  }
  cat(bold(red(
    "Hai perso! Non hai altri attacchi da compiere.\n"
  )))
  print.table(mat_board)
  return(invisible())
}
