#setwd("C:/Users/OMISTAJA/Desktop/Bayes2")
library(bayesplot)
library(ggplot2)
library(rstan)

puhelin <- read.csv(
  "mobile_phone_purchases.csv",
  sep = ";",
  na.strings = c("", " ", "NA")
)
head(puhelin)
str(puhelin)
dim(puhelin)
# koska tavoitteena mallintaa nokian puhelimen omistajuutta, 
# tehdään muuttuja nokia, joka on 1 kun omistaa nokian ja 0, kun ei:
puhelin$Nokia <- ifelse(puhelin$Q42 == 1, 1,
                        ifelse(!is.na(puhelin$Q42), 0, NA))
table(puhelin$Nokia)
# poistetaan puuttuvat havainnot
puhelin <- puhelin[complete.cases(puhelin[, c("Nokia","Ika","Sukup","Alue","Tulot")]), ]

# faktoroidaan:
puhelin$Ika <- factor(puhelin$Ika,
  levels = 1:6,
  labels = c("15–24", "25–34", "35–44", "45–54", "55–64", "65–79"))
puhelin$Sukup <- factor(puhelin$Sukup,
  levels = 1:2,
  labels = c("Mies", "Nainen"))
puhelin$Alue <- factor(puhelin$Alue,
  levels = 1:4,
  labels = c(
    "Helsinki-Uusimaa",
    "Etelä-Suomi",
    "Länsi-Suomi",
    "Itä- ja Pohjois-Suomi"))
puhelin$Tulot <- factor(puhelin$Tulot,
  levels = 1:5,
  labels = c(
    "Alle 30 000",
    "30 001–50 000",
    "50 001–70 000",
    "Yli 70 000",
    "Ei osaa sanoa / ei vastausta"))

levels(puhelin$Ika)
levels(puhelin$Sukup)
levels(puhelin$Alue)
levels(puhelin$Tulot)

# Nokian omistajien määrä
table(puhelin$Nokia)
# Nokian omistaminen selittäjittäin
prop.table(table(puhelin$Nokia, puhelin$Sukup), 2)
prop.table(table(puhelin$Nokia, puhelin$Ika), 2)
prop.table(table(puhelin$Nokia, puhelin$Alue), 2)
prop.table(table(puhelin$Nokia, puhelin$Tulot), 2)

barplot(table(puhelin$Ika[puhelin$Nokia == 1]),
        main = "Nokia-omistajien ikäjakauma",
        xlab = "Ikäryhmä",
        ylab = "Vastaajien lukumäärä",
        col = "lightblue")

barplot(table(puhelin$Tulot[puhelin$Nokia == 1]),
        main = "Nokia-omistajien tulojen jakauma",
        xlab = "Tulotaso",
        ylab = "Vastaajien lukumäärä",
        col = "pink")

barplot(table(puhelin$Alue[puhelin$Nokia == 1]),
        main = "Nokia-omistajien asuinpaikat",
        xlab = "Asuinalue",
        ylab = "Vastaajien lukumäärä",
        col = "lightgreen")



# kokeillaan ensin glm mallilla.
malli_glm <- glm(Nokia ~ Ika + Sukup + Alue + Tulot,
                 data = puhelin, family = binomial)
summary(malli_glm)
exp(cbind(OR = coef(malli_glm), confint(malli_glm)))  # vetosuhteet

# jaetaan opetus-ja testidataan
n <- nrow(puhelin)
ind <- sample(1:n, size = round(0.8 * n))

X_sel <- model.matrix(~ Ika + Sukup + Alue + Tulot, data = puhelin)[, -1] # selittäjien matriisi malliin
X_opetus <- X_sel[ind, ]
X_testi  <- X_sel[-ind, ]
y_opetus <- puhelin$Nokia[ind]
y_testi  <- puhelin$Nokia[-ind]

standata <- list(
  N = nrow(X_opetus),
  K = ncol(X_opetus),
  X = X_opetus,
  y = y_opetus
)

scode <- "
data {
  int<lower=1> N;
  int<lower=1> K;
  matrix[N,K] X;
  array[N] int<lower=0,upper=1> y;
}
parameters {
  real alpha;
  vector[K] beta;
}
model {
  alpha ~ normal(0, 5);
  beta ~ normal(0, 5);
  y ~ bernoulli_logit(alpha + X * beta);
}
"
malli1 <- stan(
  model_code = scode,
  data = standata,
  chains = 4,
  iter = 4000,
  warmup = 2000,
  refresh = 0
)

# tulokset
print(malli1, pars = c("alpha", "beta"), probs = c(0.025, 0.5, 0.975))

# kuvia
traceplot(malli1, pars = c("alpha", "beta"))
mcmc_hist(malli1, regex_pars = c("^alpha", "^beta"), bins = 20)
pairs(malli1, pars = c("alpha", "beta[1]", "beta[2]")) 
pairs(malli1, pars = c("alpha", "beta[3]", "beta[4]"))
pairs(malli1, pars = c("alpha", "beta[5]", "beta[6]"))
pairs(malli1, pars = c("beta[7]", "beta[8]", "beta[9]"))
pairs(malli1, pars = c("beta[10]", "beta[11]", "beta[12]"))


# OR betoille laskettu jokaiselle käsin erikseen

exp(0.16)
exp(1.32)
exp(1.68)
exp(1.69)
exp(2.60)
exp(0.70)
exp(-0.46)
exp(-0.09)
exp(-0.01)
exp(0.44)
exp(0.01)
exp(-0.88)
exp(0.15)


# ennusteet testidatalle
samples <- rstan::extract(malli1) # posteriorinäytteet
alpha <- as.vector(samples$alpha) 
beta  <- samples$beta               
eta   <- beta %*% t(X_testi) + alpha # testihavainnot
p_all <- plogis(eta) # ennustetut todennäköisyydet

set.seed(123)

yrep <- matrix(
  rbinom(length(p_all), size = 1, prob = as.vector(p_all)),
  nrow = nrow(p_all)
)

# Nokian omistajien osuus jokaisessa simulaatiossa
ennuste_osuus <- rowMeans(yrep)
hist(
  ennuste_osuus,
  breaks = 30,
  probability = TRUE,
  col = "lightblue",
  main = "Posterioriennustejakauma"
)

# testiaineiston todellinen osuus
abline(
  v = mean(y_testi),
  col = "red",
  lwd = 2
)
# osuus oikein testidatalla
p_new <- colMeans(p_all)# posteriorikeskiarvo
mean((p_new > 0.5) == y_testi) # 0.7383178 -> ok tarkkuus?
mean(y_testi == 0)

ppc_stat_grouped(y_testi, yrep, group = puhelin$Ika[-ind], stat = "mean")
ppc_stat_grouped(y_testi, yrep, group = puhelin$Sukup[-ind], stat = "mean")
ppc_stat_grouped(y_testi, yrep, group = puhelin$Tulot[-ind], stat = "mean")

# y_pred = toistoaineistot 
y_pred <- matrix(rbinom(length(p_all), size = 1, prob = p_all),
                 nrow = nrow(p_all))
y <- y_testi

ppc_dens_overlay(y, y_pred[1:50, ]) +
  theme_bw()






