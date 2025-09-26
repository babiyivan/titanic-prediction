####Importações####
library(readxl)
library(xlsx)
detach(tabelafinal)
attach(tabelafinal)
library(lmtest) 
library(car)
library(sandwich)
library(performance)
library(MASS)
library(dummies)
library(data.table)

tabelainicial <- read.csv("C:/Users/User/Desktop/R/Econometria 2/Projeto/titanic.csv", sep=',')
View(tabelainicial)




####Pre-processamento####

#criar variável "male" a partir de "sex"
tabelainicial$male <- with(tabelainicial, ifelse(Sex=="male", 1, 0))


#mudar nomes para os standardizar
tabelainicial= setnames(tabelainicial, old=c("Survived","Pclass", "Sex", "Age", "Siblings.Spouses.Aboard", "Parents.Children.Aboard", "Fare"), 
         new=c("survived", "pclass", "sex", "age", "sibspos", "parchild", "fare"))
View(tabelainicial)

#Criação de dummies
tabelasw<-dummy.data.frame(tabelainicial,names=c("pclass", "parchild", "sibspos"),sep="_")
tabelasw <- subset(tabelasw, select = -c(sibspos_8, parchild_6, pclass_3))
View(tabelasw)
#Percentagem de pessoas que sobreviveu
sum(tabelasw$survived)/length(tabelasw$survived)


#outliers do fare
fare <- tabelasw['fare']
boxplot(fare, tabelasw)
#retirámos os outliers acima de 500
tabelasw <- subset(tabelasw, fare<500)


#outliers do age
age <- tabelasw['age']
boxplot(age, tabelasw)
#não há outliers muito extremos, por isso não retirámos.


#Fazer value counts do sisbspos, parchild e pclass
#ver quantas observações há para cada valor do sibspos
table(tabelainicial$sibspos)
tabelanm <- subset(tabelasw, select = -c(sibspos_5))
#agregámos 5 e 8 numa única classe com 12 observações (clipping de outliers)

#ver quantas observações há para cada valor do parchild
table(tabelainicial$parchild)
tabelanm <- subset(tabelanm, select = -c(parchild_3, parchild_4, parchild_5))
#agregámos todas as observações superiores a 2 numa única classe com 15 observações 
#(clipping de outliers)

#ver quantas observações há para cada valor do pclass
table(tabelainicial$pclass)
#não há nenhum valor com baixa frequência absoluta



####Nossas Estimações####
View(tabelanm)
  ####LPM variáveis originais####
lpm<-lm(survived~male +age +fare + pclass_1 +pclass_2+ 
          sibspos_0+sibspos_1 +sibspos_2 +sibspos_3 +sibspos_4 + parchild_0+ parchild_1 +parchild_2, 
        data=tabelanm)
summary(lpm)

#_____________________________________________________________________#
#Verificar significância das variáveis
#teste t em cada variável
coeftest(lpm, vcov=hccm)
#como p-value<0.05 no fare, não são significativos
#logo retirámos do modelo


#_____________________________________________________________________#
#Testes F para os grupos de dummies
#Para o sibspos
#H0: beta(sibspos0)= beta(sibspos1)= beta(sibspos2)= beta(sibspos3)=beta(sibspos4)=0
#H1: existe pelo menos um beta diferente de 0

#Sob H0:
# F = ((Rur-Rr)/1)/((1-Rur)/n-k)

#modelo restrito
sibs_restrito = lm(survived~male +age +fare + pclass_1 +pclass_2+ 
                      parchild_0+ parchild_1 +parchild_2, 
                   data=tabelanm)
summary(sibs_restrito)

Fobs=((0.4084-0.389)/5)/((1-0.4084)/870)
Fobs
#Fobs = 5.705882
qf(0.95,5,870)
#Fcrit= 2.224393

#Conclusão: Como Fobs pertence à RR, rej H0. 
#Logo, EEE de que sibspos é importante para explicar survived

#_____________________________________________________________________#
#para o pclass
#H0: beta(pclass1)= beta(pclass2)=0
#H1: existe pelo menos um beta diferente de 0

#Sob H0:
# F = ((Rur-Rr)/1)/((1-Rur)/n-k)

#modelo restrito
pclass_restrito = lm(survived~male + age +fare + 
                       sibspos_0+sibspos_1 +sibspos_2 +sibspos_3 +sibspos_4 + 
                       parchild_0+ parchild_1 +parchild_2, data=tabelanm)
summary(pclass_restrito)

Fobs=((0.4084-0.3638)/2)/((1-0.4084)/870)
Fobs
#Fobs = 32.79412
qf(0.95,2,870)
#Fcrit= 3.006071

#Conclusão: Como Fobs pertence à RR, rej H0. 
#Logo, EEE de que pclass é importante para explicar survived


#______________________________________________________________________#
#para o parchild
#H0: beta(parchild0)= beta(parchild1)= beta(parchild2)=0
#H1: existe pelo menos um beta diferente de 0

#Sob H0:
# F = ((Rur-Rr)/1)/((1-Rur)/n-k)

#modelo restrito
parchild_restrito = lm(survived~male + age +fare +pclass_1 +pclass_2+ 
                         sibspos_0+sibspos_1 +sibspos_2 +sibspos_3 +sibspos_4, data=tabelanm)
summary(parchild_restrito)

Fobs=((0.4084-0.404)/3)/((1-0.4084)/870)
Fobs
#Fobs = 2.156863
qf(0.95,3,870)
#Fcrit= 2.615136

#Conclusão: Como Fobs não pertence à RR, não rej H0. 
#Logo, não EEE de que parchild não é importante para explicar survived

lpm<-lm(survived~male +age + pclass_1 +pclass_2+ 
          sibspos_0+sibspos_1 +sibspos_2 +sibspos_3 +sibspos_4, 
        data=tabelanm)
summary(lpm)



  ####Logit variáveis originais####
logit= glm(survived~male +age +fare + pclass_1 +pclass_2+ 
             sibspos_0+sibspos_1 +sibspos_2 +sibspos_3 +sibspos_4 + parchild_0+ parchild_1 +parchild_2, 
           family=binomial(link=logit),data=tabelanm)
summary(logit)


#_____________________________________________________________________#
#Verificar a significância das variáveis
#teste z em cada variável
coeftest(logit, vcov=hccm)
#como p-value<0.05 no age e no fare, não são significativos
#logo retirámos do modelo


#_____________________________________________________________________#
#Testes LR para os grupos de dummies
#Para o sibspos
#H0: beta(sibspos0)= beta(sibspos1)= beta(sibspos2)= beta(sibspos3)=beta(sibspos4)=0
#H1: existe pelo menos um beta diferente de 0

#Sob H0:
#LR= 2* (Lur - Lr) ~ X^2(q)
#Loglik não restrito:
Lur= logLik(logit)

#Loklik restrito
sibs_restrito = glm(survived~male + age +fare +pclass_1 +pclass_2+ 
                      parchild_0+ parchild_1 +parchild_2, 
                    family=binomial(link=logit),data=tabelanm)
Lr=logLik(sibs_restrito)

LRobs= 2* (Lur - Lr)
LRobs #27.92444

#X^2(4)= 9.49

#Conclusão: Como LRobs pertence à RR, rej H0. 
#Logo, EEE de que sibspos é importante para explicar survived


#_____________________________________________________________________#
#para o pclass
#H0: beta(pclass1)= beta(pclass2)=0
#H1: existe pelo menos um beta diferente de 0

#Sob H0:
#LR= 2* (Lur - Lr) ~ X^2(q)
#Loglik não restrito:
Lur= logLik(logit)

#Loklik restrito
pclass_restrito = glm(survived~male + age +fare + 
                        sibspos_0+sibspos_1 +sibspos_2 +sibspos_3 +sibspos_4 + 
                        parchild_0+ parchild_1 +parchild_2, 
                      family=binomial(link=logit),data=tabelanm)
Lr=logLik(pclass_restrito)

LRobs= 2* (Lur - Lr)
LRobs #58.46089

#X^2(2)= 5.99

#Conclusão: Como LRobs pertence à RR, rej H0. 
#Logo, EEE de que pclass é importante para explicar survived


#______________________________________________________________________#
#para o parchild
#H0: beta(parchild0)= beta(parchild1)= beta(parchild2)=0
#H1: existe pelo menos um beta diferente de 0

#Sob H0:
#LR= 2* (Lur - Lr) ~ X^2(q)
#Loglik não restrito:
Lur= logLik(logit)

#Loklik restrito
parchild_restrito = glm(survived~male + age +fare +pclass_1 +pclass_2+ 
                          sibspos_0+sibspos_1 +sibspos_2 +sibspos_3 +sibspos_4, 
                        family=binomial(link=logit),data=tabelanm)
Lr=logLik(parchild_restrito)

LRobs= 2* (Lur - Lr)
LRobs #3.634313

#X^2(3)= 7.82

#Conclusão: Como LRobs não pertence à RR, não rej H0. 
#Logo, não EEE de que parchild não é importante para explicar survived

logit= glm(survived~male + pclass_1 +pclass_2+ 
             sibspos_0+sibspos_1 +sibspos_2 +sibspos_3 +sibspos_4, 
           family=binomial(link=logit),data=tabelanm)
summary(logit)


  ####Probit variáveis originais####
probit= glm(survived~male +age +fare + pclass_1 +pclass_2+ 
              sibspos_0+sibspos_1 +sibspos_2 +sibspos_3 +sibspos_4 + parchild_0+ parchild_1 +parchild_2, 
            family=binomial(link=probit),data=tabelanm)
summary(probit)

#Verificar a significância das variáveis
#teste z em cada variável
coeftest(probit, vcov=hccm)
#como p-value<0.05 no fare, não é significativo
#logo retirámos do modelo


#_____________________________________________________________________#
#Testes LR para os grupos de dummies
#Para o sibspos
#H0: beta(sibspos0)= beta(sibspos1)= beta(sibspos2)= beta(sibspos3)=beta(sibspos4)=0
#H1: existe pelo menos um beta diferente de 0

#Sob H0:
#LR= 2* (Lur - Lr) ~ X^2(q)
#Loglik não restrito:
Lur= logLik(probit)

#Loklik restrito
sibs_restrito = glm(survived~male + age +fare +pclass_1 +pclass_2+ 
                      parchild_0+ parchild_1 +parchild_2, 
                    family=binomial(link=probit),data=tabelanm)
Lr=logLik(sibs_restrito)

LRobs= 2* (Lur - Lr)
LRobs #27.09032

#X^2(4)= 9.49

#Conclusão: Como LRobs pertence à RR, rej H0. 
#Logo, EEE de que sibspos é importante para explicar survived


#_____________________________________________________________________#
#para o pclass
#H0: beta(pclass1)= beta(pclass2)=0
#H1: existe pelo menos um beta diferente de 0

#Sob H0:
#LR= 2* (Lur - Lr) ~ X^2(q)
#Loglik não restrito:
Lur= logLik(probit)

#Loklik restrito
pclass_restrito = glm(survived~male + age +fare + 
                        sibspos_0+sibspos_1 +sibspos_2 +sibspos_3 +sibspos_4 + 
                        parchild_0+ parchild_1 +parchild_2, 
                      family=binomial(link=probit),data=tabelanm)
Lr=logLik(pclass_restrito)

LRobs= 2* (Lur - Lr)
LRobs #55.8733

#X^2(2)= 5.99

#Conclusão: Como LRobs pertence à RR, rej H0. 
#Logo, EEE de que pclass é importante para explicar survived


#______________________________________________________________________#
#para o parchild
#H0: beta(parchild0)= beta(parchild1)= beta(parchild2)=0
#H1: existe pelo menos um beta diferente de 0

#Sob H0:
#LR= 2* (Lur - Lr) ~ X^2(q)
#Loglik não restrito:
Lur= logLik(probit)

#Loklik restrito
parchild_restrito = glm(survived~male + age +fare +pclass_1 +pclass_2+ 
                          sibspos_0+sibspos_1 +sibspos_2 +sibspos_3 +sibspos_4, 
                        family=binomial(link=probit),data=tabelanm)
Lr=logLik(parchild_restrito)

LRobs= 2* (Lur - Lr)
LRobs #4.092248

#X^2(3)= 7.82

#Conclusão: Como LRobs não pertence à RR, não rej H0. 
#Logo, não EEE de que parchild não é importante para explicar survived

probit= glm(survived~male +age + pclass_1 +pclass_2+ 
              sibspos_0+sibspos_1 +sibspos_2 +sibspos_3 +sibspos_4, 
            family=binomial(link=probit),data=tabelanm)
summary(probit)



  ####LPM com log no age####
lpm_lage<-lm(survived~male +log(age) +fare + pclass_1 +pclass_2+ 
               sibspos_0+sibspos_1 +sibspos_2 +sibspos_3 +sibspos_4 + parchild_0+ parchild_1 +parchild_2, 
             data=tabelanm)
summary(lpm_lage)

#_____________________________________________________________________#
#Verificar significância das variáveis
#teste t em cada variável
coeftest(lpm_lage, vcov=hccm)
#como p-value<0.05 no fare, não são significativos
#logo retirámos do modelo


#_____________________________________________________________________#
#Testes F para os grupos de dummies
#Para o sibspos
#H0: beta(sibspos0)= beta(sibspos1)= beta(sibspos2)= beta(sibspos3)=beta(sibspos4)=0
#H1: existe pelo menos um beta diferente de 0

#Sob H0:
# F = ((Rur-Rr)/1)/((1-Rur)/n-k)

#modelo restrito
sibs_restrito_lage = lm(survived~male +log(age) +fare + pclass_1 +pclass_2+ 
                     parchild_0+ parchild_1 +parchild_2, 
                   data=tabelanm)
summary(sibs_restrito_lage)

Fobs=((0.4195-0.3968)/5)/((1-0.4195)/870)
Fobs
#Fobs = 6.804134
qf(0.95,5,870)
#Fcrit= 2.224393

#Conclusão: Como Fobs pertence à RR, rej H0. 
#Logo, EEE de que sibspos é importante para explicar survived

#_____________________________________________________________________#
#para o pclass
#H0: beta(pclass1)= beta(pclass2)=0
#H1: existe pelo menos um beta diferente de 0

#Sob H0:
# F = ((Rur-Rr)/1)/((1-Rur)/n-k)

#modelo restrito
pclass_restrito_lage = lm(survived~male + log(age) +fare + 
                       sibspos_0+sibspos_1 +sibspos_2 +sibspos_3 +sibspos_4 + 
                       parchild_0+ parchild_1 +parchild_2, data=tabelanm)
summary(pclass_restrito_lage)

Fobs=((0.4195-0.3762)/2)/((1-0.4195)/870)
Fobs
#Fobs = 32.44703
qf(0.95,2,870)
#Fcrit= 3.006071

#Conclusão: Como Fobs pertence à RR, rej H0. 
#Logo, EEE de que pclass é importante para explicar survived


#______________________________________________________________________#
#para o parchild
#H0: beta(parchild0)= beta(parchild1)= beta(parchild2)=0
#H1: existe pelo menos um beta diferente de 0

#Sob H0:
# F = ((Rur-Rr)/1)/((1-Rur)/n-k)

#modelo restrito
parchild_restrito_lage = lm(survived~male + log(age) +fare +pclass_1 +pclass_2+ 
                         sibspos_0+sibspos_1 +sibspos_2 +sibspos_3 +sibspos_4, data=tabelanm)
summary(parchild_restrito_lage)

Fobs=((0.4195-0.4163)/3)/((1-0.4195)/870)
Fobs
#Fobs = 1.598622
qf(0.95,3,870)
#Fcrit= 2.615136

#Conclusão: Como Fobs não pertence à RR, não rej H0. 
#Logo, não EEE de que parchild não é importante para explicar survived

lpm_lage<-lm(survived~male +log(age) + pclass_1 +pclass_2+ 
               sibspos_0+sibspos_1 +sibspos_2 +sibspos_3 +sibspos_4, 
             data=tabelanm)
summary(lpm_lage)



  ####Logit com log no age####
logit_lage= glm(survived~male +log(age) +fare + pclass_1 +pclass_2+ 
                  sibspos_0+sibspos_1 +sibspos_2 +sibspos_3 +sibspos_4 + parchild_0+ parchild_1 +parchild_2, 
                family=binomial(link=logit),data=tabelanm)
summary(logit_lage)


#_____________________________________________________________________#
#Verificar a significância das variáveis
#teste z em cada variável
coeftest(logit_lage, vcov=hccm)
#como p-value<0.05 no fare e age, não são significativos
#logo retirámos do modelo


#_____________________________________________________________________#
#Testes LR para os grupos de dummies
#Para o sibspos
#H0: beta(sibspos0)= beta(sibspos1)= beta(sibspos2)= beta(sibspos3)=beta(sibspos4)=0
#H1: existe pelo menos um beta diferente de 0

#Sob H0:
#LR= 2* (Lur - Lr) ~ X^2(q)
#Loglik não restrito:
Lur= logLik(logit_lage)

#Loklik restrito
sibs_restrito = glm(survived~male + log(age) +fare +pclass_1 +pclass_2+ 
                      parchild_0+ parchild_1 +parchild_2, 
                    family=binomial(link=logit),data=tabelanm)
Lr=logLik(sibs_restrito)

LRobs= 2* (Lur - Lr)
LRobs #32.0026

#X^2(4)= 9.49

#Conclusão: Como LRobs pertence à RR, rej H0. 
#Logo, EEE de que sibspos é importante para explicar survived


#_____________________________________________________________________#
#para o pclass
#H0: beta(pclass1)= beta(pclass2)=0
#H1: existe pelo menos um beta diferente de 0

#Sob H0:
#LR= 2* (Lur - Lr) ~ X^2(q)
#Loglik não restrito:
Lur= logLik(logit_lage)

#Loklik restrito
pclass_restrito = glm(survived~male + log(age) +fare + 
                        sibspos_0+sibspos_1 +sibspos_2 +sibspos_3 +sibspos_4 + 
                        parchild_0+ parchild_1 +parchild_2, 
                      family=binomial(link=logit),data=tabelanm)
Lr=logLik(pclass_restrito)

LRobs= 2* (Lur - Lr)
LRobs #55.65487

#X^2(2)= 5.99

#Conclusão: Como LRobs pertence à RR, rej H0. 
#Logo, EEE de que pclass é importante para explicar survived


#______________________________________________________________________#
#para o parchild
#H0: beta(parchild0)= beta(parchild1)= beta(parchild2)=0
#H1: existe pelo menos um beta diferente de 0

#Sob H0:
#LR= 2* (Lur - Lr) ~ X^2(q)
#Loglik não restrito:
Lur= logLik(logit_lage)

#Loklik restrito
parchild_restrito = glm(survived~male + log(age) +fare +pclass_1 +pclass_2+ 
                          sibspos_0+sibspos_1 +sibspos_2 +sibspos_3 +sibspos_4, 
                        family=binomial(link=logit),data=tabelanm)
Lr=logLik(parchild_restrito)

LRobs= 2* (Lur - Lr)
LRobs #3.00931

#X^2(3)= 7.82

#Conclusão: Como LRobs não pertence à RR, não rej H0. 
#Logo, não EEE de que parchild não é importante para explicar survived


logit_lage= glm(survived~male + pclass_1 +pclass_2+ 
                  sibspos_0+sibspos_1 +sibspos_2 +sibspos_3 +sibspos_4, 
                family=binomial(link=logit),data=tabelanm)
summary(logit_lage)
#Este modelo acabou por ficar igual ao logit, 
#porque retiramos as variáveis log(age), fare e as referentes ao parchild

  ####Probit com log no age####
probit_lage= glm(survived~male +log(age) +fare + pclass_1 +pclass_2+ 
                   sibspos_0+sibspos_1 +sibspos_2 +sibspos_3 +sibspos_4 + parchild_0+ parchild_1 +parchild_2, 
                 family=binomial(link=probit),data=tabelanm)
summary(probit_lage)


#_____________________________________________________________________#
#Verificar a significância das variáveis
#teste z em cada variável
coeftest(probit_lage, vcov=hccm)
#como p-value<0.05 no fare, não são significativos
#logo retirámos do modelo


#_____________________________________________________________________#
#Testes LR para os grupos de dummies
#Para o sibspos
#H0: beta(sibspos0)= beta(sibspos1)= beta(sibspos2)= beta(sibspos3)=beta(sibspos4)=0
#H1: existe pelo menos um beta diferente de 0

#Sob H0:
#LR= 2* (Lur - Lr) ~ X^2(q)
#Loglik não restrito:
Lur= logLik(probit_lage)

#Loklik restrito
sibs_restrito = glm(survived~male + log(age) +fare +pclass_1 +pclass_2+ 
                      parchild_0+ parchild_1 +parchild_2, 
                    family=binomial(link=probit),data=tabelanm)
Lr=logLik(sibs_restrito)

LRobs= 2* (Lur - Lr)
LRobs #30.56071

#X^2(4)= 9.49

#Conclusão: Como LRobs pertence à RR, rej H0. 
#Logo, EEE de que sibspos é importante para explicar survived


#_____________________________________________________________________#
#para o pclass
#H0: beta(pclass1)= beta(pclass2)=0
#H1: existe pelo menos um beta diferente de 0

#Sob H0:
#LR= 2* (Lur - Lr) ~ X^2(q)
#Loglik não restrito:
Lur= logLik(probit_lage)

#Loklik restrito
pclass_restrito = glm(survived~male + log(age) +fare + 
                        sibspos_0+sibspos_1 +sibspos_2 +sibspos_3 +sibspos_4 + 
                        parchild_0+ parchild_1 +parchild_2, 
                      family=binomial(link=probit),data=tabelanm)
Lr=logLik(pclass_restrito)

LRobs= 2* (Lur - Lr)
LRobs #53.0301

#X^2(2)= 5.99

#Conclusão: Como LRobs pertence à RR, rej H0. 
#Logo, EEE de que pclass é importante para explicar survived


#______________________________________________________________________#
#para o parchild
#H0: beta(parchild0)= beta(parchild1)= beta(parchild2)=0
#H1: existe pelo menos um beta diferente de 0

#Sob H0:
#LR= 2* (Lur - Lr) ~ X^2(q)
#Loglik não restrito:
Lur= logLik(probit_lage)

#Loklik restrito
parchild_restrito = glm(survived~male + log(age) +fare +pclass_1 +pclass_2+ 
                          sibspos_0+sibspos_1 +sibspos_2 +sibspos_3 +sibspos_4, 
                        family=binomial(link=probit),data=tabelanm)
Lr=logLik(parchild_restrito)

LRobs= 2* (Lur - Lr)
LRobs #3.805175

#X^2(3)= 7.82

#Conclusão: Como LRobs não pertence à RR, não rej H0. 
#Logo, não EEE de que parchild não é importante para explicar survived

probit_lage= glm(survived~male +log(age) +fare + pclass_1 +pclass_2+ 
                   sibspos_0+sibspos_1 +sibspos_2 +sibspos_3 +sibspos_4, 
                 family=binomial(link=probit),data=tabelanm)
summary(probit_lage)



  ####LPM com log no fare e age####

lpm_lfare<-lm(survived~male +log(age) +log(fare+1) + pclass_1 +pclass_2+ 
                sibspos_0+sibspos_1 +sibspos_2 +sibspos_3 +sibspos_4 + parchild_0+ parchild_1 +parchild_2, 
              data=tabelanm)
summary(lpm_lfare)

#_____________________________________________________________________#
#Verificar significância das variáveis
#teste t em cada variável
coeftest(lpm_lfare, vcov=hccm)
#como p-value<0.05 no log(fare + 1), não são significativos
#logo retirámos do modelo


#_____________________________________________________________________#
#Testes F para os grupos de dummies
#Para o sibspos
#H0: beta(sibspos0)= beta(sibspos1)= beta(sibspos2)= beta(sibspos3)=beta(sibspos4)=0
#H1: existe pelo menos um beta diferente de 0

#Sob H0:
# F = ((Rur-Rr)/1)/((1-Rur)/n-k)

#modelo restrito
sibs_restrito_lfare = lm(survived~male +log(age) +log(fare+1) + pclass_1 +pclass_2+ 
                          parchild_0+ parchild_1 +parchild_2, 
                        data=tabelanm)
summary(sibs_restrito_lfare)

Fobs=((0.4218-0.3969)/5)/((1-0.4218)/870)
Fobs
#Fobs = 7.493255
qf(0.95,5,870)
#Fcrit= 2.224393

#Conclusão: Como Fobs pertence à RR, rej H0. 
#Logo, EEE de que sibspos é importante para explicar survived

#_____________________________________________________________________#
#para o pclass
#H0: beta(pclass1)= beta(pclass2)=0
#H1: existe pelo menos um beta diferente de 0

#Sob H0:
# F = ((Rur-Rr)/1)/((1-Rur)/n-k)

#modelo restrito
pclass_restrito_lfare = lm(survived~male + log(age) +log(fare+1) + 
                            sibspos_0+sibspos_1 +sibspos_2 +sibspos_3 +sibspos_4 + 
                            parchild_0+ parchild_1 +parchild_2, data=tabelanm)
summary(pclass_restrito_lfare)

Fobs=((0.4218-0.3974)/2)/((1-0.4218)/870)
Fobs
#Fobs = 18.35697
qf(0.95,2,870)
#Fcrit= 3.006071

#Conclusão: Como Fobs pertence à RR, rej H0. 
#Logo, EEE de que pclass é importante para explicar survived


#______________________________________________________________________#
#para o parchild
#H0: beta(parchild0)= beta(parchild1)= beta(parchild2)=0
#H1: existe pelo menos um beta diferente de 0

#Sob H0:
# F = ((Rur-Rr)/1)/((1-Rur)/n-k)

#modelo restrito
parchild_restrito_lfare = lm(survived~male + log(age) +log(fare+1) +pclass_1 +pclass_2+ 
                              sibspos_0+sibspos_1 +sibspos_2 +sibspos_3 +sibspos_4, data=tabelanm)
summary(parchild_restrito_lfare)

Fobs=((0.4218-0.4178)/3)/((1-0.4218)/870)
Fobs
#Fobs = 2.006226
qf(0.95,3,870)
#Fcrit= 2.615136

#Conclusão: Como Fobs não pertence à RR, não rej H0. 
#Logo, não EEE de que parchild não é importante para explicar survived

lpm_lfare<-lm(survived~male +log(age) + pclass_1 +pclass_2+ 
                sibspos_0+sibspos_1 +sibspos_2 +sibspos_3 +sibspos_4, 
              data=tabelanm)
summary(lpm_lfare)



  ####Logit com log no fare e age####
logit_lfare= glm(survived~male +log(age) +log(fare+1) + pclass_1 +pclass_2+ 
                   sibspos_0+sibspos_1 +sibspos_2 +sibspos_3 +sibspos_4 + parchild_0+ parchild_1 +parchild_2, 
                 family=binomial(link=logit),data=tabelanm)
summary(logit_lfare)


#_____________________________________________________________________#
#Verificar a significância das variáveis
#teste z em cada variável
coeftest(logit_lfare, vcov=hccm)
#como p-value<0.05 no fare, não são significativos
#logo retirámos do modelo


#_____________________________________________________________________#
#Testes LR para os grupos de dummies
#Para o sibspos
#H0: beta(sibspos0)= beta(sibspos1)= beta(sibspos2)= beta(sibspos3)=beta(sibspos4)=0
#H1: existe pelo menos um beta diferente de 0

#Sob H0:
#LR= 2* (Lur - Lr) ~ X^2(q)
#Loglik não restrito:
Lur= logLik(logit_lfare)

#Loklik restrito
sibs_restrito = glm(survived~male + log(age) +log(fare+1) +pclass_1 +pclass_2+ 
                      parchild_0+ parchild_1 +parchild_2, 
                    family=binomial(link=logit),data=tabelanm)
Lr=logLik(sibs_restrito)

LRobs= 2* (Lur - Lr)
LRobs #34.74088

#X^2(4)= 9.49

#Conclusão: Como LRobs pertence à RR, rej H0. 
#Logo, EEE de que sibspos é importante para explicar survived


#_____________________________________________________________________#
#para o pclass
#H0: beta(pclass1)= beta(pclass2)=0
#H1: existe pelo menos um beta diferente de 0

#Sob H0:
#LR= 2* (Lur - Lr) ~ X^2(q)
#Loglik não restrito:
Lur= logLik(logit_lfare)

#Loklik restrito
pclass_restrito = glm(survived~male + log(age) + log(fare+1) + 
                        sibspos_0+sibspos_1 +sibspos_2 +sibspos_3 +sibspos_4 + 
                        parchild_0+ parchild_1 +parchild_2, 
                      family=binomial(link=logit),data=tabelanm)
Lr=logLik(pclass_restrito)

LRobs= 2* (Lur - Lr)
LRobs #27.27585

#X^2(2)= 5.99

#Conclusão: Como LRobs pertence à RR, rej H0. 
#Logo, EEE de que pclass é importante para explicar survived


#______________________________________________________________________#
#para o parchild
#H0: beta(parchild0)= beta(parchild1)= beta(parchild2)=0
#H1: existe pelo menos um beta diferente de 0

#Sob H0:
#LR= 2* (Lur - Lr) ~ X^2(q)
#Loglik não restrito:
Lur= logLik(logit_lfare)

#Loklik restrito
parchild_restrito = glm(survived~male + log(age) +log(fare+1) +pclass_1 +pclass_2+ 
                          sibspos_0+sibspos_1 +sibspos_2 +sibspos_3 +sibspos_4, 
                        family=binomial(link=logit),data=tabelanm)
Lr=logLik(parchild_restrito)

LRobs= 2* (Lur - Lr)
LRobs #4.396397

#X^2(3)= 7.82

#Conclusão: Como LRobs não pertence à RR, não rej H0. 
#Logo, não EEE de que parchild não é importante para explicar survived


logit_lfare= glm(survived~male +log(age) + pclass_1 +pclass_2+ 
                   sibspos_0+sibspos_1 +sibspos_2 +sibspos_3 +sibspos_4, 
                 family=binomial(link=logit),data=tabelanm)
summary(logit_lfare)

  ####Probit com log no fare####
probit_lfare= glm(survived~male +log(age) +log(fare+1) + pclass_1 +pclass_2+ 
                    sibspos_0+sibspos_1 +sibspos_2 +sibspos_3 +sibspos_4 + parchild_0+ parchild_1 +parchild_2, 
                  family=binomial(link=probit),data=tabelanm)
summary(probit_lfare)


#_____________________________________________________________________#
#Verificar a significância das variáveis
#teste z em cada variável
coeftest(probit_lfare, vcov=hccm)
#como p-value<0.05 no fare, não são significativos
#logo retirámos do modelo

#_____________________________________________________________________#
#Testes LR para os grupos de dummies
#Para o sibspos
#H0: beta(sibspos0)= beta(sibspos1)= beta(sibspos2)= beta(sibspos3)=beta(sibspos4)=0
#H1: existe pelo menos um beta diferente de 0

#Sob H0:
#LR= 2* (Lur - Lr) ~ X^2(q)
#Loglik não restrito:
Lur= logLik(probit_lfare)

#Loklik restrito
sibs_restrito = glm(survived~male + log(age) + log(fare+1) +pclass_1 +pclass_2+ 
                      parchild_0+ parchild_1 +parchild_2, 
                    family=binomial(link=probit),data=tabelanm)
Lr=logLik(sibs_restrito)

LRobs= 2* (Lur - Lr)
LRobs #33.51803

#X^2(4)= 9.49

#Conclusão: Como LRobs pertence à RR, rej H0. 
#Logo, EEE de que sibspos é importante para explicar survived


#_____________________________________________________________________#
#para o pclass
#H0: beta(pclass1)= beta(pclass2)=0
#H1: existe pelo menos um beta diferente de 0

#Sob H0:
#LR= 2* (Lur - Lr) ~ X^2(q)
#Loglik não restrito:
Lur= logLik(probit_lfare)

#Loklik restrito
pclass_restrito = glm(survived~male + log(age) + log(fare+1) + 
                        sibspos_0+sibspos_1 +sibspos_2 +sibspos_3 +sibspos_4 + 
                        parchild_0+ parchild_1 +parchild_2, 
                      family=binomial(link=probit),data=tabelanm)
Lr=logLik(pclass_restrito)

LRobs= 2* (Lur - Lr)
LRobs #25.85215

#X^2(2)= 5.99

#Conclusão: Como LRobs pertence à RR, rej H0. 
#Logo, EEE de que pclass é importante para explicar survived


#______________________________________________________________________#
#para o parchild
#H0: beta(parchild0)= beta(parchild1)= beta(parchild2)=0
#H1: existe pelo menos um beta diferente de 0

#Sob H0:
#LR= 2* (Lur - Lr) ~ X^2(q)
#Loglik não restrito:
Lur= logLik(probit_lfare)

#Loklik restrito
parchild_restrito = glm(survived~male + log(age) +log(fare+1) +pclass_1 +pclass_2+ 
                          sibspos_0+sibspos_1 +sibspos_2 +sibspos_3 +sibspos_4, 
                        family=binomial(link=probit),data=tabelanm)
Lr=logLik(parchild_restrito)

LRobs= 2* (Lur - Lr)
LRobs #5.449365

#X^2(3)= 7.82

#Conclusão: Como LRobs não pertence à RR, rej H0. 
#Logo, não EEE de que parchild é importante para explicar survived


probit_lfare= glm(survived~male +log(age) + pclass_1 +pclass_2+ 
                    sibspos_0+sibspos_1 +sibspos_2 +sibspos_3 +sibspos_4, 
                  family=binomial(link=probit),data=tabelanm)
summary(probit_lfare)

####Forward e Backward Stepwise####
#Modelos com a tabela do Stepwise
lpm_sw<-lm(survived~male +age +fare + pclass_1 +pclass_2+ 
          sibspos_0+sibspos_1 +sibspos_2 +sibspos_3 +sibspos_4 + sibspos_5+ 
          parchild_0+ parchild_1 +parchild_2+ parchild_3 + parchild_4+ parchild_5, 
        data=tabelasw)

logit_sw<- glm(survived~male +age +fare + pclass_1 +pclass_2+ 
             sibspos_0+sibspos_1 +sibspos_2 +sibspos_3 +sibspos_4 + sibspos_5+
             parchild_0+ parchild_1 +parchild_2+ parchild_3 + parchild_4+ parchild_5, 
           family=binomial(link=logit),data=tabelasw)

probit_sw<- glm(survived~male +age +fare + pclass_1 +pclass_2+ 
              sibspos_0+sibspos_1 +sibspos_2 +sibspos_3 +sibspos_4 + sibspos_5+ 
              parchild_0+ parchild_1 +parchild_2+ parchild_3 + parchild_4+ parchild_5, 
            family=binomial(link=probit),data=tabelasw)


#Stepwise Backward with LPM
stepback_lpm_sw <- stepAIC(lpm_sw, direction = "backward", trace = FALSE)
summary(stepback_lpm_sw)

#Stepwise Forward with LPM
stepfor_lpm_sw <- stepAIC(lpm_sw, direction = "forward", trace = FALSE)
summary(stepfor_lpm_sw)



#Stepwise Backward with Logit
stepback_logit_sw <- stepAIC(logit_sw, direction = "backward", trace = FALSE)
summary(stepback_logit_sw)

#Stepwise Forward with Logit
stepfor_logit_sw <- stepAIC(logit_sw, direction = "forward", trace = FALSE)
summary(stepfor_logit_sw)



#Stepwise Backward with Probit
stepback_probit_sw <- stepAIC(probit_sw, direction = "backward", trace = FALSE)
summary(stepback_probit_sw)

#Stepwise Forward with Probit
stepfor_probit_sw <- stepAIC(probit_sw, direction = "forward", trace = FALSE)
summary(stepfor_probit_sw)



####Qualidade de previsão####

modelos= c(lpm, logit, probit, lpm_lage, logit_lage, probit_lage, lpm_lfare, 
           logit_lfare, probit_lfare, stepfor_lpm_sw, stepfor_logit_sw,
           stepfor_probit_sw, stepback_lpm_sw, stepback_logit_sw, stepback_probit_sw)

nomes_modelos= c("lpm", "logit", "probit", "lpm_lage", "logit_lage", "probit_lage", "lpm_lfare", 
                 "logit_lfare", "probit_lfare", "stepfor_lpm_sw", "stepfor_logit_sw",
           "stepfor_probit_sw", "stepback_lpm_sw", "stepback_logit_sw", "stepback_probit_sw")


performance= c()


#tabela com survived real e os estimados dos vários modelos
comp_de_survival <- tabelanm["survived"]
comp_de_survival= within(comp_de_survival, lpm <- ifelse(fitted(lpm)<0.5, 0, 1))
comp_de_survival= within(comp_de_survival, logit <- ifelse(fitted(logit)<0.5, 0, 1))
comp_de_survival= within(comp_de_survival, probit <- ifelse(fitted(probit)<0.5, 0, 1))
comp_de_survival= within(comp_de_survival, lpm_lage <- ifelse(fitted(lpm_lage)<0.5, 0, 1))
comp_de_survival= within(comp_de_survival, logit_lage <- ifelse(fitted(logit_lage)<0.5, 0, 1))
comp_de_survival= within(comp_de_survival, probit_lage <- ifelse(fitted(probit_lage)<0.5, 0, 1))
comp_de_survival= within(comp_de_survival, lpm_lfare <- ifelse(fitted(lpm_lfare)<0.5, 0, 1))
comp_de_survival= within(comp_de_survival, logit_lfare <- ifelse(fitted(logit_lfare)<0.5, 0, 1))
comp_de_survival= within(comp_de_survival, probit_lfare <- ifelse(fitted(probit_lfare)<0.5, 0, 1))
comp_de_survival= within(comp_de_survival, stepfor_lpm_sw <- ifelse(fitted(stepfor_lpm_sw)<0.5, 0, 1))
comp_de_survival= within(comp_de_survival, stepfor_logit_sw <- ifelse(fitted(stepfor_logit_sw)<0.5, 0, 1))
comp_de_survival= within(comp_de_survival, stepfor_probit_sw <- ifelse(fitted(stepfor_probit_sw)<0.5, 0, 1))
comp_de_survival= within(comp_de_survival, stepback_lpm_sw <- ifelse(fitted(stepback_lpm_sw)<0.5, 0, 1))
comp_de_survival= within(comp_de_survival, stepback_logit_sw <- ifelse(fitted(stepback_logit_sw)<0.5, 0, 1))
comp_de_survival= within(comp_de_survival, stepback_probit_sw <- ifelse(fitted(stepback_probit_sw)<0.5, 0, 1))
View(comp_de_survival)

for (i in 2:length(nomes_modelos)+1){
  n_correto= ifelse(comp_de_survival$survived==comp_de_survival[i], 1, 0)
  print(sum(n_correto)/length(n_correto))
  performance[[length(performance)+1]]=sum(n_correto)/length(n_correto)
}

#Máxima performance
max(performance)

#Máxima performance é do modelo:
nomes_modelos[which.max(performance)]
#which.max(performance) 

####Testar Normalidade####
#como n=887 -> assintoticamente Normal
hist(resid(logit_lfare))
     
     
####Estudar a Heteroscedasticidade####
#como os modelos são todos heterocedásticos por natureza,
#usamos o estimador robusto da Variancia dos betas.
#Amostra grande -> centrado
coeftest(logit_lfare, vcov=hccm)


####Pseudo- R^2####
#R^2= 1- l(beta_ur)/l(beta_r)
reg_restrito= glm(survived~1, family=binomial(link=logit),data=tabelanm)

l_r=logLik(reg_restrito)
l_ur= logLik(logit_lfare)

R2= 1 - (l_ur/l_r)
R2 #0.358666

####Interpretações####
#Isabel
#male=0, age= 20, pclass= 2, sibspos= 2
preds=c(0,0,log(20),0, 1,0,0,1,0,0)
preds
logit_lfare$coefficients
xb=sum(logit_lfare$coefficients*preds)
exp(xb)/(1+exp(xb))

#Ivan
#male=1, age= 20, pclass= 2, sibspos= 2
preds=c(0,1,log(20),0, 1,0,0,1,0,0)
preds
logit_lfare$coefficients
xb=sum(logit_lfare$coefficients*preds)
exp(xb)/(1+exp(xb))

#Tiago
#male=1, age= 20, pclass=2, sibspos= >5
preds=c(0,1,log(20),0, 1,0,0,0,0,0)
preds
logit_lfare$coefficients
xb=sum(logit_lfare$coefficients*preds)
exp(xb)/(1+exp(xb))