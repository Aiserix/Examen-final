set.seed(20261207)
dir.create("datos", showWarnings = FALSE)
d <- expand.grid(replica=1:30,
                 intensidad=c("Moderada", "Alta"),
                 grupo=c("Convencional", "Neuromotor", "Combinado"))
n <- nrow(d)
d$id <- sprintf("SIM%03d", seq_len(n))
d$edad <- round(runif(n, 40, 78))
d$sesiones <- sample(6:18, n, replace=TRUE)
d$dolor0 <- sample(3:9, n, replace=TRUE)
d$distancia0 <- round(350 - 1.7*(d$edad-55) - 7*d$dolor0 + rnorm(n,0,30),1)
ef <- c(Convencional=0, Neuromotor=10, Combinado=20)[as.character(d$grupo)]
d$cambio <- round(8 + ef + 5*(d$intensidad=="Alta") +
                   13*(d$grupo=="Combinado" & d$intensidad=="Alta") +
                   1.4*d$sesiones + rnorm(n,0,12),1)
d$distancia6 <- d$distancia0 + d$cambio
z <- rnorm(n)
d$fuerza <- round(29 + 6*z + rnorm(n,0,3),2)
d$velocidad <- round(1.05 + .16*z + rnorm(n,0,.09),3)
d$levantarse <- round(14 - 2.3*z + rnorm(n,0,2.1),2)
d$equilibrio <- round(24 + 4*z + rnorm(n,0,4),2)
d$recuperacion <- rbinom(n,1,plogis(.8 + .95*(d$grupo=="Combinado") +
                                     .3*(d$grupo=="Neuromotor") -
                                     .025*(d$edad-55) - .16*d$dolor0))
latente <- .7*(d$grupo=="Combinado") + .25*(d$grupo=="Neuromotor") -
           .03*(d$edad-55) + rlogis(n)
d$limitacion <- as.character(cut(latente, c(-Inf,-.6,.9,Inf),
                                labels=c("Alta","Moderada","Baja")))
d$meses <- round(runif(n,1,6),2)
d$caidas <- rpois(n,d$meses*exp(-.3 - .45*(d$grupo=="Combinado") +
                               .018*(d$edad-60)))
t_evento <- rexp(n, rate=.015*exp(.65*(d$grupo=="Combinado") +
                                  .2*(d$grupo=="Neuromotor") -
                                  .018*(d$edad-55)))
t_censura <- runif(n,35,95)
d$dias <- round(pmin(t_evento,t_censura),2)
d$evento <- as.integer(t_evento<=t_censura)
d$replica <- NULL
write.csv(d,"datos/rehabilitacion.csv",row.names=FALSE)
mi <- d[,c("id","distancia6","grupo","edad","dolor0","distancia0","sesiones")]
# Mecanismo MAR simulado: depende solo de dolor0, que está observado.
prob_na <- plogis(-3.8 + .35*mi$dolor0)
mi$distancia6[runif(n)<prob_na] <- NA_real_
write.csv(mi,"datos/imputacion.csv",row.names=FALSE,na="")
rangos <- data.frame(
 dolor=c(1,2,2,3,4,4,5,6,6,7,8,9),
 adherencia=c(5,5,4,5,4,3,4,3,2,3,2,1),
 evaluador_a=c(1,1,2,2,2,3,3,3,4,4,4,4),
 evaluador_b=c(1,2,1,2,3,2,3,4,3,4,4,4))
write.csv(rangos,"datos/rangos.csv",row.names=FALSE)
mini <- data.frame(dias=c(2,4,5,7,8,10),evento=c(1,0,1,1,0,1))
write.csv(mini,"datos/km_manual.csv",row.names=FALSE)
