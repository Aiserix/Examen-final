# Abrir el proyecto desde su carpeta raíz, donde están datos/ y scripts/.
stopifnot(file.exists("datos/rehabilitacion.csv"))
d <- read.csv("datos/rehabilitacion.csv", stringsAsFactors=FALSE)
d$grupo <- factor(d$grupo, levels=c("Convencional","Neuromotor","Combinado"))
d$intensidad <- factor(d$intensidad, levels=c("Moderada","Alta"))
d$limitacion <- ordered(d$limitacion, levels=c("Alta","Moderada","Baja"))
stopifnot(nrow(d)==180, !anyDuplicated(d$id), all(d$meses>0))
dir.create("resultados",showWarnings=FALSE)
res <- list()
guardar <- function(clave, valor) res[[clave]] <<- unname(valor)
# Intervalos de Wald para GLM, explícitos para evitar confundirlos con perfiles.
ic_wald <- function(modelo) {
  b <- coef(modelo); se <- sqrt(diag(vcov(modelo)))
  cbind(estimacion=b, inferior=b-qnorm(.975)*se,
        superior=b+qnorm(.975)*se)
}