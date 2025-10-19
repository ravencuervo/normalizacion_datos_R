  library(dplyr)
  library(readxl)
  library(ggplot2)
  
  datos <- read_excel("datos_procesar.xlsx")
  datos$FRECUENCIA_PRINCIPAL <- as.numeric(datos$FRECUENCIA_PRINCIPAL)
  
  min_max_norm <- function(x){
    (x - min(x, na.rm = TRUE)) / (max(x, na.rm = TRUE) - min(x, na.rm = TRUE))
  }
  
  z_score_norm <- function(x){
    (x - mean(x, na.rm = TRUE)) / sd(x, na.rm = TRUE)
  }
  
  vector_norm <- function(x){
    x / sqrt(sum(x^2, na.rm = TRUE))
  }
  
  datos$MinMax <- min_max_norm(datos$FRECUENCIA_PRINCIPAL)
  datos$Zscore <- z_score_norm(datos$FRECUENCIA_PRINCIPAL)
  datos$Vectorial <- vector_norm(datos$FRECUENCIA_PRINCIPAL)
  
  ggplot(datos, aes(x = FECHA_UTC, y = MinMax)) +
    geom_point(color = "blue", size = 3) +
    geom_line(color = "blue") +
    labs(title = "Normalización Min-Max",
         x = "Fecha",
         y = "Valor Normalizado") +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
  
  ggplot(datos, aes(x = FECHA_UTC, y = Zscore)) +
    geom_point(color = "red", size = 3) +
    geom_line(color = "red") +
    labs(title = "Normalización Z-score",
         x = "Fecha",
         y = "Valor Normalizado") +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
  
  ggplot(datos, aes(x = FECHA_UTC, y = Vectorial)) +
    geom_point(color = "green", size = 3) +
    geom_line(color = "green") +
    labs(title = "Normalización Vectorial",
         x = "Fecha",
         y = "Valor Normalizado") +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
  
  ggplot(datos, aes(x = FECHA_UTC, y = FRECUENCIA_PRINCIPAL)) +
    geom_point(color = "blue", size = 3) +
    geom_line(color = "blue") +
    labs(title = "Valores Originales de FRECUENCIA_PRINCIPAL",
         x = "Fecha",
         y = "Frecuencia Principal") +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
