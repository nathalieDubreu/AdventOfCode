library(tidyverse)

cheminAcces <- "2026/import"

fichier <- paste(cheminAcces, "day1_1.txt",
                 sep = "",
                 collapse = NULL)

valeurs <- as.numeric(readLines(fichier)) 

map <- tibble(cle = valeurs) |>
  count(cle, sort = TRUE)  |>
  deframe()

star1 <- prod(as.numeric(names(map)[1:3]))
print(star1)

mapCroissant <- sort(map, decreasing = FALSE)

star2 <- prod(as.numeric(names(mapCroissant)[1:3]))
print(star2)

