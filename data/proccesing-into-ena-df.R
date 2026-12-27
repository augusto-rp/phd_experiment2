
# This code is an early version of the code I'll use to convert the raw coded files into the df I will use to conduct the ENA




# Dependencies ------------------------------------------------------------

library(httr)
library (tidyverse)
library (dplyr)
library(stringr)
library(purrr)   
library(ggplot2)
library(writexl)


# SETWD

getwd()


# Function to read codf_s0_#.xlsx files and assign them to h# objects in the global environment
read_codf_files <- function() {
  # Match files like codf_p1_s.xlsx or codf_p12_h.xlsx
  pattern <- "^codf_p(\\d+)_([hs])\\.xlsx$"
  files <- list.files(pattern = pattern, full.names = TRUE)
  
  # Build object names: codf_p1_s.xlsx -> g1_s
  obj_names <- sub(pattern, "g\\1_\\2", basename(files))
  
  # Read each file and assign it in the global environment
  for (i in seq_along(files)) {
    assign(obj_names[i], readxl::read_xlsx(files[i]), envir = .GlobalEnv)
  }
  
  invisible(obj_names)
}

# Run the function AGREGAR ALGO APRA CONSIDERAR RONDA
read_codf_files()


# Delete rows with full of NA. this rows dont containg any utterances but are created due to some value (suaully a dot) in the columnf of notes

drop_na_id_rows <- function() {
  g_names <- ls(pattern = "^g\\d+_[hs]$", envir = .GlobalEnv)
  
  for (name in g_names) {
    obj <- get(name, envir = .GlobalEnv)
    if (is.data.frame(obj) && "id" %in% names(obj)) {
      obj <- dplyr::filter(obj, !is.na(id))
      assign(name, obj, envir = .GlobalEnv)
    }
  }
}

drop_na_id_rows()



# Dropping columns not relevant for analysis
# Function to drop specified columns from all h# objects in the global environment
drop_columns_from_g_objects <- function() {
  # Get all object names starting with "h" followed by digits
  g_names <- ls(pattern = "^g\\d+_[hs]$", envir = .GlobalEnv)
  
  # Loop through each h object and drop columns 5, 21-26
  for (name in g_names) {
    obj <- get(name, envir = .GlobalEnv)
    # Ensure it's a data.frame or tibble
    if (is.data.frame(obj)) {
      # Drop columns 5, 21, 22, 23, 24, 25, 26
      obj <- obj %>% select(-c(6, 22:27))
      assign(name, obj, envir = .GlobalEnv)
    }
  }
}

# Run the function
drop_columns_from_g_objects()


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




to_ena <- function(name) {
  g <- get(name, envir = .GlobalEnv)
  m <- as.matrix(g[grep("^(funcion|actitud)\\d+$", names(g))])
  
  data.frame(
    condicion  = sub("^g\\d+_([hs])$", "\\1", name),
    grupo      = as.integer(sub("^g(\\d+)_[hs]$", "\\1", name)),
    ronda      = g$ronda,
    turno      = g$id,
    speaker    = g$speaker,
    movimiento = g$movimiento,
    sapply(act, \(a) as.integer(rowSums(m == a, na.rm = TRUE) > 0)),
    check.names = FALSE
  )
}


g_names <- ls(pattern = "^g\\d+_[hs]$", envir = .GlobalEnv)
ena <- dplyr::bind_rows(lapply(g_names, to_ena))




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


