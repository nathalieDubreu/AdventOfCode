library(tidyverse)
library(testthat)

cheminAcces <- "2026/import"

fichier <- paste(cheminAcces, "/day5_1.txt",
                 sep = "",
                 collapse = NULL)

input <- readLines(fichier)

test_that("Calcul", {
  expect_equal(calcul("..."), 16)
  expect_equal(calcul(".."), 16)
})

calcul <- function(input) {
  
  resultat <- 0
  
  
  print(resultat)
  return (resultat)
}

star1 <- calcul(input)
print(star1)

input <- paste0(readLines(fichier, warn = FALSE), collapse = "")
star2 <- calcul(input)
print(star2)
