# ===============================
# 1. Cargar librerías necesarias
# ===============================

# Instalar si no las tienes:
# install.packages("Rtsne")
# install.packages("ggplot2")
# install.packages("dplyr")

library(Rtsne)
library(ggplot2)
library(dplyr)

# ===============================
# 2. Cargar el dataset
# ===============================

data <- read.csv("data.csv")

# Ver primeras filas
head(data)

# ===============================
# 3. Preprocesamiento
# ===============================

# Eliminar columnas que no aportan información
data <- data %>% select(-id, -X)

# Guardar la variable diagnóstico
diagnosis <- data$diagnosis

# Eliminar la columna diagnóstico
data_features <- data %>% select(-diagnosis)

# Verificar si hay NA
sum(is.na(data_features))  # Debe dar 0

# Escalar los datos
data_scaled <- scale(data_features)


# ===============================
# 4. Aplicar t-SNE
# ===============================

set.seed(123)  # Para reproducibilidad

tsne_result <- Rtsne(
  data_scaled,
  dims = 2,          # Reducimos a 2 dimensiones
  perplexity = 30,   # Parámetro recomendado para este tamaño de muestra
  verbose = TRUE,
  max_iter = 500
)

# ===============================
# 5. Preparar resultados
# ===============================

tsne_data <- data.frame(
  Dim1 = tsne_result$Y[,1],
  Dim2 = tsne_result$Y[,2],
  Diagnosis = diagnosis
)

# ===============================
# 6. Visualización
# ===============================

ggplot(tsne_data, aes(x = Dim1, y = Dim2, color = Diagnosis)) +
  geom_point(size = 2, alpha = 0.8) +
  labs(
    title = "t-SNE aplicado al dataset Breast Cancer Wisconsin",
    x = "Dimensión 1",
    y = "Dimensión 2"
  ) +
  theme_minimal()

