library(tidyverse)
library(testthat)

cheminAcces <- "2026/import"

fichier <- paste(cheminAcces, "/day5_1.txt",
                 sep = "",
                 collapse = NULL)

input <- read_file(fichier)

test_that("Calcul", {
  expect_equal(calcul("[9] [*9] [/2] [1->9] [oct] [bksp]"), 4268)
})

calcul <- function(input) {
  
  resultat <- 0
  nombresTrouves <- logical(1000)
  
  input <- substr(as.character(input), 2, nchar(as.character(input)) - 1)
  
  ensembleBoutons <- strsplit(as.character(input), split = "] [", fixed = TRUE)[[1]]
  
  for (bouton1 in 1:length(ensembleBoutons)){
    for (bouton2 in 1:length(ensembleBoutons)){
      for (bouton3 in 1:length(ensembleBoutons)){
        
        listeBoutons <- list()
        listeBoutons <- append(listeBoutons, ensembleBoutons[bouton1])
        listeBoutons <- append(listeBoutons,  ensembleBoutons[bouton2])
        listeBoutons <- append(listeBoutons,  ensembleBoutons[bouton3])
        
        nombre <- fonctionSurBoutonsSelectionnes(listeBoutons)
        
        if (nombre > 0){
          print(paste0("liste = ", listeBoutons, " -> ", nombre))
        }
        
        if (!nombresTrouves[nombre + 1]) {
          nombresTrouves[nombre + 1] <- TRUE
          resultat <- resultat + nombre
        }
      }
    }
  }
  
  print(resultat)
  return (resultat)
}

fonctionSurBoutonsSelectionnes <- function(listeBoutons, nombre = 0) {

  for (i in 1:length(listeBoutons)){
    
    if (nchar(listeBoutons[i]) == 1) {
      bouton <- as.numeric(listeBoutons[i])
      
      if (bouton > 0) {
        nouveauNombre <- nombre * 10 + bouton
        
        if (nouveauNombre <= 9999) {
          nombre <- nouveauNombre
        }
      } else {
        nombre <- bouton
      }
    }
    
    bouton <- as.character(listeBoutons[[i]])
    
    if (startsWith(bouton, "*")){
      nouveauNombre <- nombre * as.numeric(substr(bouton,2,nchar(bouton)))
      if(nouveauNombre <= 9999){
        nombre <- nombre * as.numeric(substr(bouton,2,nchar(bouton)))
      }
    }
    
    else if (startsWith(bouton, "/")){
      nombre <- floor(nombre / as.numeric(substr(bouton,2,nchar(bouton))))
    }

    else if (grepl("->", bouton, fixed = TRUE)) {
      transfo <- strsplit(bouton, "->", fixed = TRUE)[[1]]
      nombre <- as.numeric(gsub(transfo[1], transfo[2], nombre))
    }
    
    else if (bouton == "oct"){
      n <- as.numeric(nombre)
      enOctal <- ""
      if (n == 0) {
        nombre <- 0
      } else {
        while (n > 0) {
          reste <- n %% 8
          enOctal <- paste0(reste, enOctal)
          n <- n %/% 8
        }
        if (as.numeric(enOctal)<= 9999){
          nombre <- as.numeric(enOctal)
        }
      }
    }
    
    else if (bouton == "bksp"){
      if (nombre < 10){
        nombre <- 0
      } else {
        nombre <- as.numeric(substr(as.character(nombre), 1, nchar(as.character(nombre)) - 1))
      }
    }
    
  }
  
  return (nombre)
}

star1 <- calcul(input)
print(star1)

test_that("Calcul", {
  expect_equal(calculStar2("[9] [*9] [/2] [1->9] [oct] [bksp]"), 35332647)
})

star2 <- calculStar2(input)
print(star2)


calculStar2 <- function(input) {
  
  resultat <- 0
  nombresTrouves <- logical(10000)
  
  input <- substr(as.character(input), 2, nchar(as.character(input)) - 1)
  
  ensembleBoutons <- strsplit(input, "] [", fixed = TRUE)[[1]]
  
  nombresATraiter <- 0
  position <- 1
  
  nombresTrouves[1] <- TRUE
  
  while (position <= length(nombresATraiter)) {
    
    nombre <- nombresATraiter[position]
    position <- position + 1
    
    for (bouton in ensembleBoutons) {
      
      nouveauNombre <- fonctionSurBoutonsSelectionnes(bouton, nombre)
      
      if (is.na(nouveauNombre) || !is.finite(nouveauNombre) ||
          nouveauNombre < 0 || nouveauNombre > 9999 ||
          nouveauNombre != floor(nouveauNombre)) {
        next
      }
      
      indice <- nouveauNombre + 1
      
      if (!nombresTrouves[indice]) {
        
        nombresTrouves[indice] <- TRUE
        resultat <- resultat + nouveauNombre
        
        nombresATraiter <- c(nombresATraiter, nouveauNombre)
      }
    }
  }
  
  return(resultat)
}
