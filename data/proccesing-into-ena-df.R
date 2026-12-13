
# This code is an early version of the code I'll use to convert the raw coded files into the df I will sue to conduct the ENA




# Dependencies ------------------------------------------------------------

library(httr)
library (tidyverse)
library (dplyr)
library(stringr)
library(purrr)   
library(ggplot2)
library(writexl)


# SETWD




# Function to read codf_s0_#.xlsx files and assign them to h# objects in the global environment
read_codf_files <- function() {
  # Get all matching files in the current directory
  files <- list.files(pattern = "^codf_s0_\\d+\\.xlsx$", full.names = TRUE)
  
  # Extract the number from each filename (e.g., "codf_s0_1.xlsx" -> 1)
  nums <- gsub(".*codf_s0_(\\d+)\\.xlsx", "\\1", basename(files)) # cambiar esto con nuevos nombres
  
  # Read each file and assign to h# in the global environment
  for (i in seq_along(files)) {
    assign(paste0("h", nums[i]), readxl::read_xlsx(files[i]), envir = .GlobalEnv)
  }
}

# Run the function AGREGAR ALGO APRA CONSIDERAR RONDA
read_codf_files()


# Dropping columns not relevant for analysis
# Function to drop specified columns from all h# objects in the global environment
drop_columns_from_h_objects <- function() {
  # Get all object names starting with "h" followed by digits
  h_names <- ls(pattern = "^h\\d+$", envir = .GlobalEnv)
  
  # Loop through each h object and drop columns 5, 21-26
  for (name in h_names) {
    obj <- get(name, envir = .GlobalEnv)
    # Ensure it's a data.frame or tibble
    if (is.data.frame(obj)) {
      # Drop columns 5, 21, 22, 23, 24, 25, 26
      obj <- obj %>% select(-c(5, 21:26))
      assign(name, obj, envir = .GlobalEnv)
    }
  }
}

# Run the function
drop_columns_from_h_objects()


#  Creating df for ENA with all possible codes

# Columns for ENA df
columnas <- c(
  "condicion", "ronda", "grupo", "speaker","turno", "movimiento",
  "estimasocial_p", "estimasocial_n",
  "sancionsocial_p", "sancionsocial_n",
  "afecto_p", "afecto_n",
  "reaccion_p", "reaccion_n",
  "composicion_p", "composicion_n",
  "valuacion_p", "valuacion_n",
  "poder_p", "poder_n",
  "conflictividad_p", "conflictividad_n",
  "integridad_p", "integridad_n",
  "impacto_p", "impacto_n",
  "rft_n","rft_o","dmdr","p_afir","p_ccdr", "p_resp", "p_pron", "p_jstf", "cnsdr"
)



ena<-data.frame(matrix(ncol=length(columnas), nrow=0))
colnames(ena)<-columnas


act <- c("estimasocial_p","estimasocial_n","sancionsocial_p","sancionsocial_n",
         "afecto_p","afecto_n","reaccion_p","reaccion_n",
         "composicion_p","composicion_n","valuacion_p","valuacion_n",
         "poder_p","poder_n","conflictividad_p","conflictividad_n",
         "integridad_p","integridad_n", "impacto_p", "impacto_n",
         "rft_n","rft_o","dmdr","p_afir","p_ccdr", "p_resp", "p_pron", "p_jstf", "cnsdr")



to_ena <- function(h, cond, grupo) {
  m <- as.matrix(h[grep("^(funcion|actitud)\\d+$", names(h))])
  data.frame(condicion = cond, grupo = grupo, ronda = 1,turno=h$id,  #cambiar a que ronda sea en funcion 
             speaker = h$speaker, movimiento = h$movimiento,
             sapply(act, \(a) as.integer(rowSums(m == a, na.rm = TRUE) > 0)),
             check.names = FALSE)
}

ena <- rbind(
  to_ena(h1, "H", 1), to_ena(h2, "H", 2),   # (object to bind, condition, group)
  to_ena(h3, "S", 3), to_ena(h4, "S", 4),
  to_ena(h5, "H",5)
)


###### I can rewrite it with a reduced selection of categories for the analysis. As there asre some differences that are not as important when dealing with this kind of analysis


reduc_columnas <- c(
  "condicion", "grupo", "ronda", "speaker", "turno", "movimiento",
  "refutar", "demandar", "acordar", "respaldar", "reforzar", "considerar",
  "juicio_p", "juicio_n",
  "afecto_p", "afecto_n",
  "apreciacion_p", "apreciacion_n"
)

reduc_act <- list(
  juicio_p       = c("estimasocial_p", "sancionsocial_p"),
  juicio_n       = c("estimasocial_n", "sancionsocial_n"),
  afecto_p       = "afecto_p",
  afecto_n       = "afecto_n",
  apreciacion_p  = c("reaccion_p", "composicion_p", "valuacion_p", "poder_p",
                     "conflictividad_p", "integridad_p", "impacto_p"),
  apreciacion_n  = c("reaccion_n", "composicion_n", "valuacion_n", "poder_n",
                     "conflictividad_n", "integridad_n", "impacto_n"),
  refutar        = c("rft_n", "rft_o"),    
  demandar       = "dmdr",
  acordar        = c("p_afir", "p_ccdr"),
  respaldar      = "p_resp",
  reforzar       = c("p_pron", "p_jstf"),
  considerar     = "cnsdr"
)

reduce_from_ena <- function(df) {
  out <- df[, c("condicion", "grupo", "ronda", "speaker", "turno", "movimiento")]
  for (nm in names(reduc_act)) {
    cols <- reduc_act[[nm]]
    cols <- intersect(cols, names(df))     # drop any missing source columns
    if (length(cols) == 0) {
      out[[nm]] <- 0L
    } else {
      m <- as.matrix(df[cols])
      out[[nm]] <- as.integer(rowSums(m, na.rm = TRUE) > 0)
    }
  }
  out[, reduc_columnas]
}

reduc_ena <- reduce_from_ena(ena)


#### Now I have the object on which I will conduct the ENA

# Create .csv to be use in analysis/ena_analysis.R


write.csv(reduc_ena, "reduc_ena.csv", row.names = FALSE)


