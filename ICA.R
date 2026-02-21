
# ------------------------------
# 1. Instalar y cargar librerías
# ------------------------------

library(fastICA)
library(ggplot2)

# ------------------------------
# 2. Cargar el dataset
# ------------------------------

# El archivo debe contener únicamente columnas numéricas
# Cada columna representa un canal EEG
# Cada fila representa una muestra en el tiempo

data <- read.csv("subject-info.csv")

# Verificar estructura del dataset
str(data)

# ------------------------------
# 3. Preprocesamiento
# ------------------------------

data_numeric <- data[, sapply(data, is.numeric)]

# Verificar estructura
str(data_numeric)

# Convertir a matriz
X <- as.matrix(data_numeric)

# Escalar
X_scaled <- scale(X)

# ------------------------------
# 4. Aplicar ICA
# ------------------------------

# Definir número de componentes independientes
# Generalmente igual o menor al número de canales
# Definir número de componentes automáticamente
n_components <- ncol(data_numeric)

set.seed(123)

ica_result <- fastICA(
  X_scaled,
  n.comp = n_components,
  method = "C",
  maxit = 200
)

# Extraer componentes
S <- ica_result$S

# Ver dimensiones
dim(S)

# ------------------------------
# 5. Extraer resultados
# ------------------------------

# S contiene las componentes independientes
S <- ica_result$S

# A es la matriz de mezcla
A <- ica_result$A

# ------------------------------
# 6. Visualización de componentes
# ------------------------------

# Graficar todas las componentes independientes
num_ic <- ncol(S)

par(mfrow = c(ceiling(num_ic/2), 2))

for(i in 1:num_ic){
  plot(S[,i],
       type="l",
       main=paste("Componente Independiente", i),
       xlab="Tiempo",
       ylab="Amplitud")
}

# Volver a una sola gráfica
par(mfrow = c(1,1))

# ------------------------------
# 7. Visualización comparativa
# ------------------------------

# Comparar una señal original vs una componente independiente

plot(X_scaled[,1], type="l",
     main="Canal Original vs Componente ICA",
     ylab="Amplitud",
     xlab="Tiempo")

lines(S[,1], col="red")

legend("topright",
       legend=c("Canal Original", "Componente ICA 1"),
       col=c("black","red"),
       lty=1)