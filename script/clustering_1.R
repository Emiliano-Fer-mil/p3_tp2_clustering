## librería para rutas relativas
## install.library('here')

library(here)

## levantar datos

dataset <- read.csv(here('data', 'clientes.csv'));

str (dataset)

# 'data.frame':	26 obs. of  3 variables:
#   $ mail : chr  "nisl@adipiscingelit.org" "dui.Fusce.diam@non.edu" "nisl.Maecenas@vitaeorciPhasellus.org" "justo.nec@Aenean.edu" ...
# $ edad : int  18 21 22 24 26 26 27 30 31 35 ...
# $ gasto: int  10 11 22 15 12 13 14 33 39 37 ...

cat("edad minima:", min(dataset$edad), "max:", max(dataset$edad), "\n")
cat("gasto minimo:", min(dataset$gasto), "max:", max(dataset$gasto), "\n")

> str (dataset)
'data.frame':	26 obs. of  3 variables:
  $ mail : chr  "nisl@adipiscingelit.org" "dui.Fusce.diam@non.edu" "nisl.Maecenas@vitaeorciPhasellus.org" "justo.nec@Aenean.edu" ...
$ edad : int  18 21 22 24 26 26 27 30 31 35 ...
$ gasto: int  10 11 22 15 12 13 14 33 39 37 ...
> min(dataset$edad)
[1] 18

> print"edad minima: ", min(dataset$edad);
Error: unexpected string constant en "print"edad minima: ""

> cat("edad minima:", min(dataset$edad), "max:", max(dataset$edad), "\n")
edad minima: 18 max: 55 
> cat("edad minima:", min(dataset$edad), "max:", max(dataset$edad), "\n")

# edad minima: 18 max: 55 
# gasto minimo: 10 max: 47 

# ver estadisticas basicas del dataset
summary (dataset$edad)
summary (dataset$gasto)

 
# ver los deciles del dataset
quantile(dataset$edad, c(0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9))
quantile(dataset$gasto, c(0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9))

# ploteo básico, distribución de la muestra
library(ggplot2)
ggplot(dataset, aes(x=edad, y=gasto)) +
  geom_point(color = "black", size=1) +
  geom_hline(yintercept = mean(dataset$gasto), color="blue", linetype = "dashed") + 
  geom_hline(yintercept = median(dataset$gasto), color="blue") + 
  geom_hline(yintercept = quantile(dataset$gasto, probs = 0.25), color="green", linetype = "dashed") + 
  geom_hline(yintercept = quantile(dataset$gasto, probs = 0.5), color="green", linetype = "dashed") + 
  geom_hline(yintercept = quantile(dataset$gasto, probs = 0.75), color="green", linetype = "dashed")

# elbow method para esta muestra:

set.seed(1234)
wcss<-vector()
for (k in 1:10){
  wcss[k]<-sum(kmeans(dataset[, c("edad", "gasto")], centers=k)$withinss)
}

ggplot()+
  geom_point(aes (x = 1:10, y=wcss), color="black", size=1)+
  geom_line(aes(x=1:10, y=wcss), color = "blue")+
  ggtitle("Método del Codo") + 
  xlab ("k centros")+
  ylab ("wcss")

# prueba con 5 a 7 centroides (a partir de calculo de codo)

set.seed(1234)
vec_kmeans_5 <- kmeans (dataset [, c("edad", "gasto")],
    centers=5,
    iter.max = 500,
    nstart = 5)

vec_kmeans_6 <- kmeans (dataset [, c("edad", "gasto")],
                        centers=6,
                        iter.max = 500,
                        nstart = 5)

vec_kmeans_7 <- kmeans (dataset [, c("edad", "gasto")],
                        centers=7,
                        iter.max = 500,
                        nstart = 5)

# AGREGAR las asignaciones de cluster de cada objeto generado al data frame original
# convertir la matriz "centers" de cada objeto a formato dataframe
dataset$cluster_5 <- vec_kmeans_5$cluster
centros_5 <- as.data.frame(vec_kmeans_5$centers)

dataset$cluster_6 <- vec_kmeans_6$cluster
centros_6 <- as.data.frame(vec_kmeans_6$centers)

dataset$cluster_7 <- vec_kmeans_7$cluster
centros_7 <- as.data.frame(vec_kmeans_7$centers)

# graficas de cada uno de ls resultados de 5 a 7 centros
# utiliza dataset para graficar puntos y colorea de acuerdo a asignación de clusttr

ggplot(dataset, aes(x=edad, y=gasto, color=factor(cluster_5)))+
  geom_point(size = 1) + 
  geom_point( data = centros_5, aes(x = edad, y= gasto), color="black", size = 1)+
  ggtitle("clientes agrupados k=5 kmeans")+
  xlab("edad")+
  ylab("gasto")
  
