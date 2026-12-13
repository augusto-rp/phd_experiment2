
# Use df build from code in data/

# setwd to phd_experiment2


# Dependencies ------------------------------------------------------------

library(rENA)
library(tma)
library(readxl)
library(httr)
library (tidyverse)
library (dplyr)
library(stringr)
library(purrr)   
library(ggplot2)
library(writexl)


# Open file

reduc_ena<-read.csv("data/reduc_ena.csv")



# ENA ---------------------------------------------------------------------

# 1 DEFINICIONES

unitCols = c("condicion", "grupo") # Une dos columnas que sirven para identificar unidades posibles. En mi caso lo mas probable es que seria la columna para identificar Condicion y Grupo, o Grupo y Ronda

codeCols = c('refutar', 'demandar', 'acordar', 'respaldar', 'reforzar', 'considerar',
             'juicio_p', 'juicio_n',
             'afecto_p', 'afecto_n',
             'apreciacion_p', 'apreciacion_n')

conversationCols = c("grupo") # Para la base de datos de ejemplo esto indica que las conversaciones son entre aquellas lineas que compartan mismo valor en todo esto. En mi caso seria grupo, ronda
# ad ronda afterwards
window.size.back = 4   # One rpoblems is that if a persons has 4 movements only connection between themselves are going to be measured. I have to collapse all movimientos of the same person in the same line

groupVar = "condicion" # "Condition" is the column used as our grouping variable. Se maximiza diferencia entre condiciones
groups = c("H", "S") # "FirstGame" and "SecondGame" are the two unique values of the "Condition" column
mean = TRUE #Usa rotación de promedios

# metaCols = c("")

# For analysis in which i wanna collapse all movements of the same speaker in the same row
collapse_turns   <- TRUE  # TRUE one line = one turn (all movimientos of the same speaker collapsed)  FALSE: one line = one movimiento

turnCols         <- c("condicion", "grupo", "ronda", "speaker", "turno")   # columns that identify one turn

funcionCols <- c("refutar", "demandar", "acordar", "respaldar", "reforzar", "considerar")
actitudCols <- c("juicio_p", "juicio_n", "afecto_p", "afecto_n", "apreciacion_p", "apreciacion_n")
stopifnot(all(c(funcionCols, actitudCols, unitCols, conversationCols, groupVar, turnCols) %in% names(reduc_ena)))


# Before conducting the ENA i have to collapse all movimientos into a single turn. If not speakers with more movimientos per speaking turn will count double or triple

if (collapse_turns) {
  grp <- unique(c(turnCols, unitCols, conversationCols))
  reduc_ena_turnos <- reduc_ena %>%
    mutate(.row = row_number()) %>%
    group_by(across(all_of(grp))) %>%
    summarise(.last = max(.row), .n = n(), .row = min(.row),
              across(all_of(codeCols), ~ as.integer(any(. > 0, na.rm = TRUE))),
              .groups = "drop") %>%
    arrange(.row)
  if (any(reduc_ena_turnos$.last - reduc_ena_turnos$.row + 1 != reduc_ena_turnos$.n))
    warning("Algunos turnos no son contiguos en reduc_ena: revisa que 'turno' identifique un solo turno por hablante")
  reduc_ena_turnos <- reduc_ena_turnos %>% select(-.row, -.last, -.n) %>% as.data.frame()
} else {
  reduc_ena_turnos <- reduc_ena
}



# Armar ENA


set.ena <-
  ena(
    data = reduc_ena_turnos,
    units = unitCols,
    codes = codeCols,
    conversation = conversationCols,
    window.size.back = 4,
    groupVar = groupVar,
    groups = groups,
    mean = TRUE
  )



# Visualize


## Each condifion apart
# Subset lineweights for FirstGame
grupo1<- as.matrix(set.ena$line.weights$condicion$H)

# Subset lineweights for SecondGame
grupo2 <- as.matrix(set.ena$line.weights$condicion$S)

# Cálculo de redes promedio, y guardarlas como vectores

humor.x <- as.vector(colMeans(grupo1))
serio.x <- as.vector(colMeans(grupo2))

# Ploteo de cada red por separado

ena.plot(set.ena, title = "Promedio humor") |>
  ena.plot.network(network = humor.x, colors = c("orange"))

ena.plot(set.ena, title = "Promedio serio") |>
  ena.plot.network(network = serio.x, colors = c("blue"))


# Build network with differences between conditions


sustraccion.x <- humor.x  - serio.x # No importa orden

ena.plot(set.ena, title = "Sutracción: Humor (naranja) - Serio (azul)")|>
  ena.plot.network(network = sustraccion.x * 5, # Optional rescaling of the line weights
                   colors = c("orange1", "blue"))



## Network of one particular case


grupo5 <-as.matrix(set.ena$line.weights$ENA_UNIT$`H::5`)  # subset ENA point solo para grupo X durante condicion H
grupo5.point <- as.matrix(set.ena$points$ENA_UNIT$`H::5`) 


ena.plot(set.ena, title = "Individual network: Grupo5") |>
  ena.plot.network(network = grupo5, colors = c("#F0027F"))|>
  ena.plot.points(points = grupo5.point, colors = c("blue"), shape = "diamond")