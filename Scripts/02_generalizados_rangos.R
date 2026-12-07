# Preguntas 9 a 15.
mb <- glm(recuperacion ~ grupo + edad + dolor0,
          family=binomial(link="logit"),data=d)
print(summary(mb));print(exp(ic_wald(mb)))
wb <- ic_wald(mb)["grupoCombinado",]
guardar("P9_beta",wb[1]);guardar("P9_or",exp(wb[1]))
guardar("P9_inf",exp(wb[2]));guardar("P9_sup",exp(wb[3]))
guardar("P9_p",coef(summary(mb))["grupoCombinado",4])
nd <- data.frame(grupo=factor("Combinado",levels=levels(d$grupo)),
                 edad=60,dolor0=6)
guardar("P9_prob",predict(mb,nd,type="response"))
mo <- MASS::polr(limitacion ~ grupo + edad,data=d,
                 method="logistic",Hess=TRUE)
print(summary(mo));print(exp(coef(mo)))
guardar("P10_beta",coef(mo)["grupoCombinado"])
guardar("P10_or",exp(coef(mo)["grupoCombinado"]))
mp <- glm(caidas ~ grupo + edad + offset(log(meses)),
          family=poisson(link="log"),data=d)
print(summary(mp));print(exp(ic_wald(mp)))
wp <- ic_wald(mp)["grupoCombinado",]
guardar("P11_beta",wp[1]);guardar("P11_irr",exp(wp[1]))
guardar("P11_inf",exp(wp[2]));guardar("P11_sup",exp(wp[3]))
disp <- sum(residuals(mp,type="pearson")^2)/df.residual(mp)
guardar("P13_dispersion",disp)
# El caso 12 usa esta tabla independiente y ficticia de 120 pacientes.
tab <- matrix(c(36,24,24,36),nrow=2,byrow=TRUE,
              dimnames=list(programa=c("Supervisado","Domiciliario"),
                            recuperacion=c("Si","No")))
cc <- chisq.test(tab,correct=FALSE)
print(cc);print(cc$expected)
guardar("P12_chi",cc$statistic);guardar("P12_p",cc$p.value)
guardar("P12_min_esperado",min(cc$expected))
rr <- read.csv("datos/rangos.csv")
sp <- cor.test(rr$dolor,rr$adherencia,method="spearman",exact=FALSE)
ke <- cor.test(rr$evaluador_a,rr$evaluador_b,method="kendall",exact=FALSE)
print(sp);print(ke)
guardar("P14_rho",sp$estimate);guardar("P14_p",sp$p.value)
guardar("P15_tau",ke$estimate);guardar("P15_p",ke$p.value)
# Si hay empates, cor(..., method="kendall") calcula tau-b.
# Una asociación de rangos no prueba concordancia exacta entre evaluadores.
