# Preguntas 16 a 18: evento=1 indica ALTA FUNCIONAL; 0 indica censura.
mini <- read.csv("datos/km_manual.csv")
km0 <- survival::survfit(survival::Surv(dias,evento) ~ 1,data=mini)
print(summary(km0));guardar("P16_S5",summary(km0,times=5)$surv)
guardar("P16_mediana",unname(summary(km0)$table["median"]))
km <- survival::survfit(survival::Surv(dias,evento) ~ grupo,data=d)
lr <- survival::survdiff(survival::Surv(dias,evento) ~ grupo,data=d,rho=0)
print(km);print(lr)
guardar("P17_chi",lr$chisq)
guardar("P17_gl",length(lr$n)-1)
guardar("P17_p",pchisq(lr$chisq,df=length(lr$n)-1,lower.tail=FALSE))
sk <- summary(km)
write.csv(data.frame(grupo=as.character(sk$strata),tiempo=sk$time,
                    supervivencia=sk$surv,n_riesgo=sk$n.risk),
          "resultados/curvas_km.csv",row.names=FALSE)
pdf("resultados/kaplan_meier.pdf",width=8,height=5)
plot(km,col=c("#1E3E52","#9D5028","#2C7660"),lty=1:3,lwd=2,
     xlab="Días desde el ingreso",ylab="Probabilidad de seguir sin alta funcional",
     mark.time=TRUE,conf.int=FALSE)
legend("topright",legend=levels(d$grupo),col=c("#1E3E52","#9D5028","#2C7660"),
       lty=1:3,lwd=2,bty="n");dev.off()
mc <- survival::coxph(survival::Surv(dias,evento) ~ grupo + edad + dolor0,
                      data=d,x=TRUE)
print(summary(mc));print(survival::cox.zph(mc))
sc <- summary(mc)
guardar("P18_hr",sc$conf.int["grupoCombinado","exp(coef)"])
guardar("P18_inf",sc$conf.int["grupoCombinado","lower .95"])
guardar("P18_sup",sc$conf.int["grupoCombinado","upper .95"])
guardar("P18_p",sc$coefficients["grupoCombinado","Pr(>|z|)"])
