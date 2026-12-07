library(tidyverse)
library(testthat)

cheminAcces <- "2026/import"

fichier <- paste(cheminAcces, "/day4_1.txt",
                 sep = "",
                 collapse = NULL)

input <- readLines(fichier)

test_that("Calcul", {
  expect_equal(calcul("rgbrgbrgbr
?rv
o??v???y
??bg?v??
??b?????
???"), 16)})

star1 <- calcul(input)
print(star1)

input <- paste0(readLines(fichier, warn = FALSE), collapse = "")
star2 <- calcul(input)
print(star2)

calcul <- function(input) {

  resultat <- 0
  
  lignes <- readLines(textConnection(input))
  
  for (i in seq_along(lignes)){
    
    unSeulCaractere <- grepl("^\\?*([a-z])(\\?|\\1)*$|^\\?+$", lignes[i])
    
    if(unSeulCaractere){
      resultat = resultat + 1
      print(paste0(lignes[i], " -> " , 1))
      next
    }
    
    ligne <- gsub("^\\?+|\\?+$", "", lignes[i])
    
    for (j in 2:nchar(ligne)) {
      
      maChaine <- substr(ligne, 1, j)
      
      ok <- TRUE
      
      if (j < nchar(ligne)) {
        for (k in (j + 1):nchar(ligne)) {
          
          positionDansLaChaine <- ((k - 1) %% j) + 1
          
          caractereTemplate <- substr(maChaine, positionDansLaChaine, positionDansLaChaine)
          caractereLigne <- substr(ligne, k, k)
          
          if (caractereTemplate == "?" && caractereLigne != "?") {
            substr(maChaine, positionDansLaChaine, positionDansLaChaine) <- caractereLigne
            
          } else if (caractereLigne != "?" && caractereTemplate != "?" && caractereLigne != caractereTemplate) {
            ok <- FALSE
            break
          }
        }
      }
      
      if (ok) {
        resultat <- resultat + nchar(maChaine)
        break
      }
    }
    
  }
  
  print(resultat)
  return (resultat)
}
