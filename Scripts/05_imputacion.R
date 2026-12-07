# Preguntas 22 y 23. Imputación para INFERENCIA, no preprocesamiento predictivo.
install.packages('mice')
if (!requireNamespace("mice",quietly=TRUE))
  stop("Instale mice antes de ejecutar: install.packages('mice')")
mi <- read.csv("datos/imputacion.csv",stringsAsFactors=FALSE)
mi$grupo <- factor(mi$grupo,levels=levels(d$grupo))
ids_mi <- mi$id
mi$id <- NULL                         # El identificador nunca se imputa.
ini <- mice::mice(mi,maxit=0,printFlag=FALSE)
met <- ini$method; met[] <- ""; met["distancia6"] <- "pmm"
pred <- ini$predictorMatrix
pred[,] <- 0
pred["distancia6",c("grupo","edad","dolor0","distancia0","sesiones")] <- 1
imp <- mice::mice(mi,m=20,maxit=20,method=met,predictorMatrix=pred,
                  seed=2026,printFlag=FALSE)
ajustes <- with(imp,lm(distancia6 ~ grupo + edad + dolor0 + distancia0 + sesiones))
combinado <- mice::pool(ajustes)
print(summary(combinado,conf.int=TRUE))
print(imp$loggedEvents)
write.csv(summary(combinado,conf.int=TRUE),"resultados/imputacion_pool.csv",
          row.names=FALSE)
pdf("resultados/diagnostico_imputacion.pdf",width=8,height=5)
print(plot(imp));dev.off()
guardar("P22_perdidos",sum(is.na(mi$distancia6)))
guardar("P22_pct",100*mean(is.na(mi$distancia6)))
# Ejercicio manual de reglas de Rubin: 3 estimaciones independientes dadas.
Q <- c(2,2.4,2.2); U <- rep(.16,3); m <- length(Q)
Qbar <- mean(Q); Ubar <- mean(U); B <- var(Q)
Tvar <- Ubar + (1+1/m)*B
guardar("P23_Qbar",Qbar);guardar("P23_Ubar",Ubar)
guardar("P23_B",B);guardar("P23_T",Tvar);guardar("P23_SE",sqrt(Tvar))
# No promediar p-valores ni analizar únicamente complete(imp,1).
# En datos reales: revisar convergencia, plausibilidad, Monte Carlo y MNAR.
