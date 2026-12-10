View(iris)
a=kmeans(iris[,1:4],3)
a$cluster

table(a$cluster)
table(a$cluster,iris[,5])

# Simulación
x=cbind(rnorm(100,1000,100),
        c(rnorm(50),rnorm(50,10,1)))
plot(x,pch=16)
#k-means datos originales
res=kmeans(x,2)
plot(x,col=c("green","red")[res$cluster],pch=16)
# Estandarización
xs=scale(x)
plot(xs,pch=16)
#k-means datos estandarizados
res=kmeans(xs,2)
plot(x,col=c("green","red")[res$cluster],pch=16)



library(foreign)
distritos=read.spss("distritos.sav",
                    use.value.labels=TRUE, max.value.labels=Inf, to.data.frame=TRUE)
colnames(distritos) <- tolower(colnames(distritos))
nombres=distritos[,1]
distritos=distritos[,-1]
rownames(distritos)=nombres
head(distritos)
View(distritos)
library(cluster)
dim(distritos)

diss.distritos=daisy(scale(distritos))
par(mfrow=c(1,3))
for(h in 2:4){
  res=kmeans(scale(distritos),h)
  plot(silhouette(res$cluster,diss.distritos))
}

library(fcp)
wss<-numeric()
for(h in 2:10){
  b<-kmeans(distritos,h)
  wss[h-1]<-b$tot.withinss
}
plot(2:10,wss,type="b")

res=kmeans(scale(distritos),2)
plotcluster(distritos,res$cluster)



# ============================================
# 1. Cargar librerías necesarias
# ============================================
library(factoextra)   # Para visualización de PCA y clusters
library(ggplot2)
library(cluster)

# ============================================
# 2. Aplicar PCA
# ============================================
pca <- prcomp(distritos, scale. = TRUE)  # Escalar variables

# Ver resumen del PCA (varianza explicada)
summary(pca)

# ============================================
# 3. K-means con 2 clusters
# ============================================
set.seed(123)  # Para reproducibilidad
res <- kmeans(scale(distritos), centers = 2, nstart = 25)

# Ver resultados del clustering
print(res)

# ============================================
# 4. Extraer componentes PC1 y PC2
# ============================================
pca_data <- data.frame(
  PC1 = pca$x[, 1],
  PC2 = pca$x[, 2],
  Cluster = as.factor(res$cluster)
)

# ============================================
# 5. Gráfico de clusters en PC1 vs PC2
# ============================================
ggplot(pca_data, aes(x = PC1, y = PC2, color = Cluster)) +
  geom_point(size = 3, alpha = 0.8) +
  stat_ellipse(level = 0.68, linetype = "dashed") +
  labs(
    title = "Clusters K-means (k=2) sobre componentes PCA",
    subtitle = "Proyección en PC1 vs PC2",
    x = paste0("PC1 (", round(summary(pca)$importance[2,1]*100, 1), "%)"),
    y = paste0("PC2 (", round(summary(pca)$importance[2,2]*100, 1), "%)"),
    color = "Cluster"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    plot.subtitle = element_text(hjust = 0.5),
    legend.position = "right"
  )
str(distritos)
summary(distritos)


# ============================================
# 1. Librerías
# ============================================
library(fmsb)       # Para gráficos de radar clásicos
library(ggplot2)
library(dplyr)
library(tidyr)

# ============================================
# 2. Preparar datos: K-means con 2 clusters
# ============================================
# OJO: excluir la columna 'distrito' si existe (es texto)
vars <- c("ocu_vivi", "pobpjov", "sinelect", "sinagua", 
          "pea1619", "pocprin", "peam15")

set.seed(123)
res <- kmeans(scale(distritos[, vars]), centers = 2, nstart = 25)

# Agregar cluster al data.frame
distritos$cluster <- as.factor(res$cluster)

# ============================================
# 3. Calcular promedio de cada indicador por cluster
# ============================================
prom_cluster <- distritos %>%
  group_by(cluster) %>%
  summarise(across(all_of(vars), mean, .names = "{.col}"))

print(prom_cluster)

# ============================================
# 4. Gráfico de radar con fmsb
# ============================================
# fmsb requiere: fila 1 = máximo, fila 2 = mínimo, luego los datos
radar_data <- as.data.frame(prom_cluster[, vars])
rownames(radar_data) <- paste("Cluster", prom_cluster$cluster)

# Definir máximos y mínimos (usamos los del dataset original)
max_min <- data.frame(
  ocu_vivi = c(max(distritos$ocu_vivi), min(distritos$ocu_vivi)),
  pobpjov  = c(max(distritos$pobpjov),  min(distritos$pobpjov)),
  sinelect = c(max(distritos$sinelect), min(distritos$sinelect)),
  sinagua  = c(max(distritos$sinagua),  min(distritos$sinagua)),
  pea1619  = c(max(distritos$pea1619),  min(distritos$pea1619)),
  pocprin  = c(max(distritos$pocprin),  min(distritos$pocprin)),
  peam15   = c(max(distritos$peam15),   min(distritos$peam15))
)
rownames(max_min) <- c("Max", "Min")

radar_plot <- rbind(max_min, radar_data)

# Gráfico radar
radarchart(
  radar_plot,
  axistype = 1,
  pcol   = c("red", "blue"),
  pfcol  = c(scales::alpha("red", 0.3), scales::alpha("blue", 0.3)),
  plwd   = 2,
  plty   = c(1, 2),
  cglcol = "grey70",
  cglty  = 3,
  axislabcol = "grey30",
  caxislabels = seq(0, 100, 25),
  vlcex  = 0.9,
  title  = "Perfil promedio por cluster (indicadores distritos de Lima)"
)

legend(
  x = "topright",
  legend = rownames(radar_data),
  col = c("red", "blue"),
  lty = c(1, 2),
  lwd = 2,
  bty = "n"
)



library(factoextra)

pca <- prcomp(distritos[, vars], scale. = TRUE)
set.seed(123)
res <- kmeans(scale(distritos[, vars]), centers = 2, nstart = 25)

fviz_pca_biplot(
  pca,
  geom.ind = c("point", "text"),          # puntos + etiquetas de distritos
  geom.var = c("arrow", "text"),          # flechas + nombres de variables
  col.ind  = as.factor(res$cluster),      # color por cluster
  palette  = c("red", "blue"),
  addEllipses = TRUE,                     # elipses por cluster
  ellipse.level = 0.68,
  repel = TRUE,                           # evita solapamiento de textos
  pointsize = 2.5,
  labelsize = 3,
  arrowsize = 0.8,
  title = "Biplot PCA - Clusters K-means (k=2)",
  legend.title = "Cluster"
) +
  theme_minimal()



