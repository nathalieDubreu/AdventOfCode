library(tidyverse)
library(testthat)

cheminAcces <- "2026/import"

fichier <- paste(cheminAcces, "/day2_1.txt",
                 sep = "",
                 collapse = NULL)

input <- read_file(fichier)

cles <- c("r", "o", "y", "g", "b", "v")
valeurs <- c(1,2,3,4,5,6)
map <- tibble(cle = cles, valeur = valeurs) |> deframe()

calculerNombreDeplacements <- function(sequence, trier = FALSE) {
  deplacements <- strsplit(sequence, "")[[1]]
  
  if (trier){
    deplacements <- deplacements[order(match(deplacements, c("r", "v", "b", "g", "y", "o")))]
  }
  
  if (deplacements[1] == "r") {
    nbDeplacements = 6
  } else {
    nbDeplacements = map[[deplacements[1]]] - 1
  }
  
  for (i in 1:(length(deplacements) - 1)) {
    actuel <- deplacements[i]
    suivant <- deplacements[i + 1]
    if (actuel == suivant) {
      nbDeplacements = nbDeplacements + 6
    } else {
      if (map[[suivant]] > map[[actuel]]){
        nbDeplacements = nbDeplacements + (map[[suivant]] - map[[actuel]])
      } else {
        nbDeplacements = nbDeplacements + 6 + (map[[suivant]] - map[[actuel]])
      }
    }
  }
  return (nbDeplacements)
}

test_that("Calcul des déplacements", {
  expect_equal(calculerNombreDeplacements("obbvb"), 16)
  expect_equal(calculerNombreDeplacements("roygbv"), 11)
  expect_equal(calculerNombreDeplacements("vbgyor"), 30)
  expect_equal(calculerNombreDeplacements("vvvvvv"), 35)
})

star1 <- calculerNombreDeplacements(input)
print(star1)


test_that("Calcul des déplacements ordonnés", {
  expect_equal(calculerNombreDeplacements("rybryb", trier = TRUE), 32)
  expect_equal(calculerNombreDeplacements("groovyyoyo", trier = TRUE), 55)
  expect_equal(calculerNombreDeplacements("roygbvroygbvroygbv", trier = TRUE), 103)
})

star2 <- calculerNombreDeplacements(input, trier = TRUE)
print(star2)


