# Harjoitustyön koodit
# Henriikka Mikkonen 5op

setwd("C:/Users/OMISTAJA/Desktop/elinaikamallit")
syopa <- read.csv("E1199_2A.csv") # luetaan data

# tutkitaan aineistoa
head(syopa)
dim(syopa)
table(syopa$Arm)
str(syopa)
syopa$Arm <- factor(syopa$Arm, levels = c("d1", "d3", "p1", "p3"))
levels(syopa$Arm) # "d1" "d3" "p1" "p3"
table(syopa$Event)
prop.table(table(syopa$Event))
summary(syopa$Time)
# histogrammi datasta
hist(syopa$Time, main = "Taudittoman elossaoloajan jakauma", xlab = "Aika")
table(syopa$Arm, syopa$Event)

library(survival) # kirjasto käyttöön

# Kaplanin-Meierin kestofunktioestimaatit:
kmfit <- survfit(Surv(Time, Event) ~ Arm, syopa)

# kaikki hoitoryhmät samassa kuvassa
plot(kmfit, xlab="t", ylab="S(t)", main="kestofunktioestimaatit hoitoryhmille",
      col = c("red", "pink", "blue", "lightblue"),lwd =2)
legend("bottomleft", legend = c("Dosetakseli 1 vk välein",
                                "Dosetakseli 3vk välein",
                                "Paklitakseli 1vk välein",
                                "Paklitakseli 3vk välein"),
       col = c("red","pink", "blue", "lightblue"), lwd = 2 )

# kokeillaan nyt ryhmät erikseen

# paklitakseliryhmät
pakli <- subset(syopa, Arm %in% c("p1", "p3"))
pakli$Arm <- factor(pakli$Arm, levels = c("p1", "p3"))

# Kaplan-Meier-estimaatit
km_pakli <- survfit(Surv(Time, Event) ~ Arm, data = pakli)

# Piirretään kuvaaja
plot(km_pakli,
     col =c("blue", "lightblue"),lwd = 2, xlab = "t", ylab = "S(t)",
     main = "Paklitakselin annosteluryhmät", conf.int = T)
legend("bottomleft", legend = c("1 vk välein", "3 vk välein"),col = c("blue", "lightblue"),
       lwd = 2)

# dosetakseliryhmät
dose <- subset(syopa, Arm %in% c("d1", "d3"))
dose$Arm <- factor(dose$Arm, levels = c("d1", "d3"))

# Sovitetaan Kaplan-Meier-estimaatit
km_dose <- survfit(Surv(Time, Event) ~ Arm, data = dose)

# Piirretään kuvaaja
plot(km_dose,
     col =  c("red","pink"), lwd = 2, xlab = "t", ylab = "S(t)", conf.int = T,
     main = "Dosetakselin annosteluryhmät")
legend("bottomleft", legend = c("1 vk välein", "3 vk välein"), col =  c("red","pink"),
       lwd = 2)

# testataan kestofunktioiden eroja:
# yleisesti kaikille:
survdiff(Surv(Time, Event) ~ Arm, data = syopa) # log-rank,  p= 4e-04
survdiff(Surv(Time, Event) ~ Arm, data = syopa, rho = 1) # peto-peto, p= 3e-04
# - > eroja on

#Paklitakseliryhmät:

# Log-rank (Mantel)
survdiff(Surv(Time, Event) ~ Arm , data = pakli ) # tässä rho = 0  oletuksena
# p= 0.002
# Peto-Peto
survdiff(Surv(Time, Event ) ~ Arm , data = pakli, rho = 1) # tässä rho = 1
# p= 7e-04
# kumpikin p-arvo pieni

# dosetakseliryhmät:

survdiff(Surv(Time, Event) ~ Arm , data = dose )
# p= 0.004
survdiff(Surv(Time, Event ) ~ Arm , data = dose, rho = 1)
# p= 0.007

# tässäkin aika pieniä p-arvoja

# MALLINNUS:
# Aiemmin sovitettiin Kaplanin-meierin kestofunktioestimaatit ryhmille,
# kokeillaan nyt muita parametrisiakin malleja

# weibull
weibull_malli <- survreg(Surv(Time, Event) ~ Arm, data = syopa, dist = "weibull")
summary(weibull_malli)

# Eksponentiaalinen malli
exp_malli <- survreg(Surv(Time, Event) ~ Arm, data = syopa, dist = "exponential")
summary(exp_malli)

# log-normal
lnorm_malli <- survreg(Surv(Time, Event) ~ Arm, data = syopa, dist = "lognormal")
summary(lnorm_malli)

# log-logistinen
llogis_malli <- survreg(Surv(Time, Event) ~ Arm, data = syopa, dist = "loglogistic")
summary(llogis_malli)

#vmallinvalintaa
AIC(weibull_malli, exp_malli, lnorm_malli, llogis_malli)
# AIC arvojen perusteella parametrisista malleista log-normal voisi olla parhain.

# piirretään km mallin kanssa päällekäin:

ryhmat <- levels(syopa$Arm)
aika   <- seq(0.05, 12, length.out = 200)   # ei nollaa, koska log(0) ei ole määritelty
plot(kmfit, col = c("red", "pink", "blue", "lightblue"), lwd = 2, xlab = "t", ylab = "S(t)",
     main = "Kaplan–Meier ja log-normaali malli")
sigma <- lnorm_malli$scale
for (i in seq_along(ryhmat)) {
  uusi <- data.frame(Arm = factor(ryhmat[i], levels = levels(syopa$Arm)))
  mu   <- predict(lnorm_malli, newdata = uusi, type = "lp")
  lines(aika, 1 - pnorm((log(aika) - mu) / sigma),
        col = c("red", "pink", "blue", "lightblue")[i], lwd = 2, lty = 2)
}
legend("bottomleft",
       legend = c(paste(ryhmat, "KM"), paste(ryhmat, "log-normaali")),
       col = rep(c("red", "pink", "blue", "lightblue"), 2), lty = c(rep(1, 4), rep(2, 4)), lwd = 2, cex = 0.75)

# coxin malli
cox_malli<- coxph(Surv(Time, Event) ~ Arm, data = syopa)
summary(cox_malli) # Tätä ei voi vertailla aic muiden kanssa

# Coxin mallin oletukset:
#verrannollisten uhkien oletus
cox.zph(cox_malli) #pieni p -> uhkasuhde ei ihan vakio..?
zph <- cox.zph(cox_malli, terms=F)
zph
par(mfrow = c(1,1))
for (j in seq_along(coef(cox_malli))) {
  plot(zph[j])
  abline(h = coef(cox_malli)[j], col = "red", lty = 2, lwd = 2)
} # suunnilleen vaakasuorat

# piirretään jokaiselle ryhmälle erikseen, vertailuryhmänä siis d1
par(mfrow = c(2, 2))
for (j in seq_along(coef(cox_malli))) {
  plot(zph, var = j,
       main = names(coef(cox_malli))[j])
  abline(h = coef(cox_malli)[j],
         col = "red", lty = 2, lwd = 2)
}
par(mfrow = c(1, 2))
# martingaalijäännökset
mart <- residuals(cox_malli, type = "martingale")
plot(mart,
     xlab = "Havainto",
     ylab = "Martingaalijäännös",
     main = "martingaalijäännökset")
abline(h = 0, lty = 2, col = "red")

# devianssijäännökset
dev <- residuals(cox_malli, type = "deviance")
plot(dev,
     xlab = "Havainto",
     ylab = "Devianssijäännös",
     main = "devianssijäännökset")
abline(h = 0, lty = 2, col = "red")

# kokeillaan piirtää coxin malli km mallin päälle

# Coxin ennustekäyrät
cox_malli <- coxph(Surv(Time, Event) ~ Arm, data = syopa)
cox_ennuste <- survfit(cox_malli, newdata = data.frame(Arm = levels(syopa$Arm)))
plot(kmfit, col = c("red", "pink", "blue", "lightblue"), lwd = 2, xlab = "Aika", ylab = "S(t)", main="Kaplan-Meier ja Coxin verrannollisten uhkien malli ")
lines(cox_ennuste, col = c("red", "pink", "blue", "lightblue"), lwd = 2, lty = 2, conf.int = FALSE)
legend("bottomleft",
       legend = c(paste(ryhmat, "KM"), paste(ryhmat, "Cox")),
       col = rep(c("red", "pink", "blue", "lightblue"), 2), lty = c(rep(1, 4), rep(2, 4)), lwd = 2, cex = 0.75)



# Kertoimet ja niiden 95 %:n luottamusvälit
confint(lnorm_malli)
# Eksponentoidut kertoimet
exp(coef(lnorm_malli))
# Eksponentoitujen kertoimien 95 %:n luottamusvälit
exp(confint(cox_malli))
exp(coef(cox_malli))
# Molemmat mallit vaikuttaa hyviltä, valitaan nyt kuitenkin log-normal

# Jäännöstarkasteluja log-normal mallille

# Cox–Snell-jäännökset lognormaalimallille
Fhat <- psurvreg(q = syopa$Time,
                 mean = lnorm_malli$linear.predictors,
                 scale = lnorm_malli$scale,
                 distribution = lnorm_malli$dist)
syopa$res <- -log(1 - Fhat)

#jäännösten Kaplan–Meier ja kumulatiivinen uhka
par(mfrow = c(1, 2))
kol <- c("red", "green", "blue", "orange")

plot(survfit(Surv(res, Event) ~ Arm, data = syopa),
     col = kol, conf.int = T)
curve(exp(-x), add = TRUE, col = "black", lty = 2, lwd=2)


plot(survfit(Surv(res, Event) ~ Arm, data = syopa),
     col = kol, conf.int = T, cumhaz = TRUE)
abline(a = 0, b = 1, col = "black", lty = 2, lwd=2)




