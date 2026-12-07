# Preguntas 19 a 21. Solo medidas basales para PCA/clustering exploratorio.
X <- d[,c("fuerza","velocidad","levantarse","equilibrio")]
pca <- prcomp(X,center=TRUE,scale.=TRUE)
pr <- pca$sdev^2/sum(pca$sdev^2)
print(pr);print(cumsum(pr));print(pca$rotation)
for(i in 1:4) guardar(paste0("P20_prop",i),pr[i])
write.csv(pca$rotation,"resultados/cargas_pca.csv")
set.seed(2026)
Z <- scale(X)
km3 <- kmeans(Z,centers=3,nstart=50)
print(km3$centers);print(km3$size)
write.csv(km3$centers,"resultados/centroides.csv")
sil <- sapply(2:6,function(k) {
  set.seed(2026)
  g <- kmeans(Z,centers=k,nstart=50)
  mean(cluster::silhouette(g$cluster,dist(Z))[,"sil_width"])
})
print(data.frame(k=2:6,silueta=sil))
# Flujo predictivo libre de la fuga mostrada en la pregunta 19:
set.seed(2026)
ids_train <- sample(d$id,size=floor(.7*nrow(d)))
train <- d[d$id %in% ids_train,]
test <- d[!d$id %in% ids_train,]
predictores <- c("edad","fuerza","velocidad")
Xtrain <- scale(train[,predictores])
Xtest <- scale(test[,predictores],center=attr(Xtrain,"scaled:center"),
               scale=attr(Xtrain,"scaled:scale"))
train_modelo <- data.frame(recuperacion=train$recuperacion,Xtrain)
test_modelo <- data.frame(Xtest)
clasificador <- glm(recuperacion ~ .,data=train_modelo,family=binomial())
prob <- predict(clasificador,newdata=test_modelo,type="response")
print(table(observado=test$recuperacion,predicho=as.integer(prob>=.5)))
# Es una demostración de partición. Ajustar hiperparámetros y preprocesamiento
# dentro de cada fold de validación, sin consultar el conjunto de prueba.
