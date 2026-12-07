library(tidyverse)
library(testthat)

cheminAcces <- "2026/import"

fichier <- paste(cheminAcces, "/day3_1.txt",
                 sep = "",
                 collapse = NULL)

input <- readLines(fichier)

test_that("Calcul des carrés", {
  expect_equal(calculerNombreCarres(".#..#
.....
.....
.#..#
....."), 1)
  expect_equal(calculerNombreCarres("#.###
.##.#
##.##
.#.#.
.##.#"), 1)
  expect_equal(calculerNombreCarres(".##..
.##.#
.....
#.##.
..##."), 2)
})

star1 <- calculerNombreCarres(input)
print(star1)

test_that("Calcul des carrés", {
  expect_equal(calculerNombreCarres("#...#
.....
.....
.....
#...#", autoriserRotation = TRUE), 1)
  expect_equal(calculerNombreCarres(".#...
....#
.....
#....
...#.", autoriserRotation = TRUE), 1)
  expect_equal(calculerNombreCarres("..#....
....#..
.#....#
...#...
#....#.
..#....
....#..", autoriserRotation = TRUE), 6)
  expect_equal(calculerNombreCarres("#.###
.##.#
##.##
.#.#.
.##.#", autoriserRotation = TRUE), 5)
  expect_equal(calculerNombreCarres("#######
#######
#######
#######
#######
#######
#######", autoriserRotation = TRUE), 196)
})

star2 <- calculerNombreCarres(input, autoriserRotation = TRUE)


angleDroit <- function(A, B, C) {
  (A[1]-B[1])*(C[1]-B[1]) +
    (A[2]-B[2])*(C[2]-B[2]) == 0
}


calculerNombreCarres <- function(input, autoriserRotation = FALSE) {
  
  carresTrouves <- new.env(hash = TRUE, parent = emptyenv())
  
  dieses <- data.frame(ligne = numeric(), colonne = numeric())
  nbCarres = 0
  
  lignes <- readLines(textConnection(input))
  
  for (i in seq_along(lignes)){
    pointsDeLaLigne <- strsplit(lignes[i],"")[[1]]
    positionsSurLaLigne <- which(pointsDeLaLigne == "#")
    for (j in positionsSurLaLigne){
      dieses <- rbind(dieses,data.frame(ligne = i, colonne = j))
    }
  }
  
  for(carre in 1:nrow(dieses)){
    for(carreSuivant in carre:nrow(dieses)){
      if(carreSuivant > carre){
        if (dieses$ligne[carre] == dieses$ligne[carreSuivant]){
          
          p1 <- which(
            dieses$ligne == dieses$ligne[carre] +
              (dieses$colonne[carreSuivant] - dieses$colonne[carre]) &
              dieses$colonne == dieses$colonne[carre]
          )
          
          if(length(p1) > 0){
            
            p2 <- which(
              dieses$ligne == dieses$ligne[carre] +
                (dieses$colonne[carreSuivant] - dieses$colonne[carre]) &
                dieses$colonne == dieses$colonne[carreSuivant]
            )
            
            if (length(p2) > 0){
              
              signature <- paste(
                sort(c(carre, carreSuivant, p1, p2)),
                collapse = "-"
              )
              
              if (!exists(signature, envir = carresTrouves, inherits = FALSE)) {
                
                assign(signature, TRUE, envir = carresTrouves)
                nbCarres <- nbCarres + 1L
                
                if (nbCarres %% 50 == 0) {
                  print(nbCarres)
                }
              }
            }
          }
        } else if(autoriserRotation){
          
          resultat1 <- integer(0)
          resultat2 <- integer(0)
          
          resultat1 <- which(
            dieses$ligne == (dieses$ligne[carre] + abs(dieses$colonne[carreSuivant] - dieses$colonne[carre])) &
              dieses$colonne == (dieses$colonne[carre] + (dieses$ligne[carreSuivant] - dieses$ligne[carre])) &
              (dieses$ligne != dieses$ligne[carreSuivant] |
                 dieses$colonne != dieses$colonne[carreSuivant]))
          
          if (length(resultat1) > 0){
            resultat2 <- which(
              dieses$ligne == (dieses$ligne[carreSuivant] + abs(dieses$colonne[carreSuivant] - dieses$colonne[carre])) &
                dieses$colonne == (dieses$colonne[carreSuivant] + (dieses$ligne[carreSuivant] - dieses$ligne[carre])) &
                (dieses$ligne != dieses$ligne[carreSuivant] |
                   dieses$colonne != dieses$colonne[carreSuivant]))
            
            if (length(resultat2) > 0){
              A <- c(dieses$ligne[carre], dieses$colonne[carre])
              B <- c(dieses$ligne[carreSuivant], dieses$colonne[carreSuivant])
              C <- c(dieses$ligne[resultat1], dieses$colonne[resultat1])
              D <- c(dieses$ligne[resultat2], dieses$colonne[resultat2])
              
              if (angleDroit(A, B, C) ||
                  angleDroit(A, B, D) ||
                  angleDroit(A, C, D) ||
                  angleDroit(B, C, D)){
                
                signature <- paste(
                  sort(c(carre, carreSuivant, resultat1, resultat2)),
                  collapse = "-"
                )
                
                if (!exists(signature, envir = carresTrouves, inherits = FALSE)) {
                  
                  assign(signature, TRUE, envir = carresTrouves)
                  nbCarres <- nbCarres + 1L
                  
                }
              }
            }
          } 
          
          if (length(resultat1) == 0 || length(resultat2) == 0) {
            
            resultat1 <- which(
              dieses$ligne == (dieses$ligne[carre] + abs(dieses$colonne[carreSuivant] - dieses$colonne[carre])) &
                dieses$colonne == (dieses$colonne[carre] - (dieses$ligne[carreSuivant] - dieses$ligne[carre])) &
                (dieses$ligne != dieses$ligne[carreSuivant] |
                   dieses$colonne != dieses$colonne[carreSuivant]))
            
            if (length(resultat1) > 0){
              resultat2 <- which(
                dieses$ligne == (dieses$ligne[carreSuivant] + abs(dieses$colonne[carreSuivant] - dieses$colonne[carre])) &
                  dieses$colonne == (dieses$colonne[carreSuivant] - (dieses$ligne[carreSuivant] - dieses$ligne[carre])) &
                  (dieses$ligne != dieses$ligne[carreSuivant] |
                     dieses$colonne != dieses$colonne[carreSuivant]))
            }
            
            if (length(resultat2) > 0){
              A <- c(dieses$ligne[carre], dieses$colonne[carre])
              B <- c(dieses$ligne[carreSuivant], dieses$colonne[carreSuivant])
              C <- c(dieses$ligne[resultat1], dieses$colonne[resultat1])
              D <- c(dieses$ligne[resultat2], dieses$colonne[resultat2])
              
              if (angleDroit(A, B, C) ||
                  angleDroit(A, B, D) ||
                  angleDroit(A, C, D) ||
                  angleDroit(B, C, D)){
                
                signature <- paste(
                  sort(c(carre, carreSuivant, resultat1, resultat2)),
                  collapse = "-"
                )
                
                if (!exists(signature, envir = carresTrouves, inherits = FALSE)) {
                  
                  assign(signature, TRUE, envir = carresTrouves)
                  nbCarres <- nbCarres + 1L
                  
                }
                
              }
              
            }
          }
        }
      }}}
  
  print(nbCarres)
  return (nbCarres)
}
