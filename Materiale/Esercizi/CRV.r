CRV <- function(type, percsplit, kfold) {
  
  df_dataset <- data.frame(matrix(sample(500, 500), nrow = 100, ncol = 5))
  
  if (type == "Random") {
    dir.create("Testing/Random")
    dir.create("Training/Random")
    df_dataset$FlagTesting <-
      factor(ifelse(runif(nrow(df_dataset)) >= percsplit, FALSE, TRUE))
    list_dataset <- split(df_dataset, df_dataset$FlagTesting)
    write.csv(
      list_dataset$`FALSE`,
      "Training/Random/Random_Training.csv",
      row.names = FALSE,
      quote = FALSE
    )
    write.csv(
      list_dataset$`TRUE`,
      "Testing/Random/Random_Testing.csv",
      row.names = FALSE,
      quote = FALSE
    )
    return(invisible())
  }
  
  if (type == "K-fold") {
    dir.create("Testing/Kfold")
    dir.create("Training/Kfold")
    rowsbyfold <- nrow(df_dataset) / 5
    rowid <- seq(0, nrow(df_dataset), rowsbyfold)
    for (i in 1:(length(rowid) - 1)) {
      df_Test <- df_dataset[rowid[i]:rowid[i + 1], ]
      df_Train <-
        df_dataset[!row.names(df_dataset) %in% row.names(df_Test), ]
      write.csv(
        df_Train,
        paste0("Training/Kfold/Kfold_Training_", i, ".csv"),
        row.names = FALSE,
        quote = FALSE
      )
      write.csv(
        df_Test,
        paste0("Testing/Kfold/Kfold_Testing_", i, ".csv"),
        row.names = FALSE,
        quote = FALSE
      )
    }
    return(invisible())
  }
  
  if (type == "LVO") {
    dir.create("Testing/LVO")
    dir.create("Training/LVO")
    for (i in 1:nrow(df_dataset)) {
      df_Test <- df_dataset[i, , drop = FALSE]
      df_Train <-
        df_dataset[!row.names(df_dataset) %in% row.names(df_Test), ]
      write.csv(
        df_Train,
        paste0("Training/LVO/LVO_Training_", i, ".csv"),
        row.names = FALSE,
        quote = FALSE
      )
      write.csv(
        df_Test,
        paste0("Testing/LVO/LVO_Testing_", i, ".csv"),
        row.names = FALSE,
        quote = FALSE
      )
    }
    return(invisible())
  }
}


# Esecuzione Codice -------------------------------------------------------

CRV(type="Random",percsplit = 0.2,kfold=5)
CRV(type="K-fold",percsplit = 0.2,kfold=5)
CRV(type="LVO",percsplit = 0.2,kfold=5)
