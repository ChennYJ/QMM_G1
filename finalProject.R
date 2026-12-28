#import the cleaned data (296 responses, 27 columns): "Processed Dataset.xlsx"#
#install.packages("readxl")#
library(readxl)
data1 <- as.data.frame(read_excel("Processed Dataset.xlsx"))

#data preparation for our own file (not part of EFA)#
#save control variables BEFORE removing them#
#col 1 = generational cohort (0 = Gen Y, 1 = Gen Z)#
#col 26 = gender (0 = female, 1 = male); col 27 = income (1-5)#
controls <- data1[, c(1, 26, 27)]
names(controls) <- c("cohort", "gender", "income")
table(controls$cohort)   # 0 = 65, 1 = 231

#drop 3 non-scale columns (generation, gender, income) before EFA#
data1 <- data1[, 2:25]
ncol(data1)   # should be 24
names(data1)  # should be fit1 ... intention5

#load and use three packages for EFA#
install.packages("corpcor")
install.packages("GPArotation")
install.packages("psych")
library(corpcor)
library(GPArotation)
library(psych)

#before EFA: check eigenvalue, which decides the number of factors in the command#
ev <- eigen(cor(data1))
ev$values

#EFA_step 1: use all the questions for the variables in the model#
#4 eigenvalues > 1, but the model has 5 variables, so nfactors = 5#
pc1 <- principal(data1, nfactors=5, rotate="varimax")
print.psych(pc1, digits=3, sort=TRUE)
#result: preference and intention load on the same factor (RC1)#

#EFA_step 2: no matter what we drop, preference and intention stay together,#
#so we split EFA into two datasets (dataA and dataB)#

#dataA: drop all preferences (fit, novelty, connection, intention; 20 questions)#
dataA <- data1[, !(names(data1) %in% c("preference1","preference2",
                                       "preference3","preference4"))]
ncol(dataA)   # should be 20
evA <- eigen(cor(dataA))
evA$values    # 4 eigenvalues > 1, so nfactors = 4
pcA <- principal(dataA, nfactors=4, rotate="varimax")
print.psych(pcA, digits=3, sort=TRUE)

#dataB: only intention and preferences (9 questions)#
dataB <- data1[, c("preference1","preference2","preference3","preference4",
                   "intention1","intention2","intention3","intention4","intention5")]
ncol(dataB)   # should be 9
evB <- eigen(cor(dataB))
evB$values    # only 1 eigenvalue > 1; nfactors = 2 based on theory (2 variables)
pcB <- principal(dataB, nfactors=2, rotate="varimax")
print.psych(pcB, digits=3, sort=TRUE)

#############################################################
#reliability and validity: use data1 (all 24 questions)#

#Cronbach's alpha: specify which question belongs to which variable#
ffit <- data1[, c('fit1','fit2','fit3','fit4')]
fnovelty <- data1[, c('novelty1','novelty2','novelty3','novelty4')]
fconnection <- data1[, c('connection1','connection2','connection3','connection4',
                         'connection5','connection6','connection7')]
fpreference <- data1[, c('preference1','preference2','preference3','preference4')]
fintention <- data1[, c('intention1','intention2','intention3','intention4','intention5')]

#Examine each variable's Cronbach's alpha#
alpha(ffit)
alpha(fnovelty)
alpha(fconnection)
alpha(fpreference)
alpha(fintention)

#############################################################
#Step 5: validity (lecture 5)#

#create variables: combine questions (average)#
attach(data1)
data1$fit <- (fit1+fit2+fit3+fit4)/4
data1$novelty <- (novelty1+novelty2+novelty3+novelty4)/4
data1$connection <- (connection1+connection2+connection3+connection4+connection5+connection6+connection7)/7
data1$preference <- (preference1+preference2+preference3+preference4)/4
data1$intention <- (intention1+intention2+intention3+intention4+intention5)/5
detach(data1)

#examine correlation coefficients of variables (10 pairs)#
correlation1 <- cor(data1$fit, data1$novelty, method = 'pearson')
correlation1
correlation2 <- cor(data1$fit, data1$connection, method = 'pearson')
correlation2
correlation3 <- cor(data1$fit, data1$preference, method = 'pearson')
correlation3
correlation4 <- cor(data1$fit, data1$intention, method = 'pearson')
correlation4
correlation5 <- cor(data1$novelty, data1$connection, method = 'pearson')
correlation5
correlation6 <- cor(data1$novelty, data1$preference, method = 'pearson')
correlation6
correlation7 <- cor(data1$novelty, data1$intention, method = 'pearson')
correlation7
correlation8 <- cor(data1$connection, data1$preference, method = 'pearson')
correlation8
correlation9 <- cor(data1$connection, data1$intention, method = 'pearson')
correlation9
correlation10 <- cor(data1$preference, data1$intention, method = 'pearson')
correlation10

#implement confirmatory factor analysis (CFA)#
#install the package for CFA, lavaan#
install.packages("lavaan", dependencies = TRUE)
library(lavaan)

#create factors/variables and their questions#
m1 <- 'f1 =~ fit1+fit2+fit3+fit4
       f2 =~ novelty1+novelty2+novelty3+novelty4
       f3 =~ connection1+connection2+connection3+connection4+connection5+connection6+connection7
       f4 =~ preference1+preference2+preference3+preference4
       f5 =~ intention1+intention2+intention3+intention4+intention5'

#implement CFA#
cfa1 <- cfa(m1, data=data1)
summary(cfa1, fit.measures=TRUE, standardized=TRUE)

#############################################################
#Step 6: descriptive statistics#
#put composite scores and control variables together#
data3 <- cbind(data1, controls)

install.packages("vtable")
library(vtable)
st(data3, vars = c('fit','novelty','connection','preference','intention'),
   digits = 2, summ = c('notNA(x)','mean(x)','sd(x)'))

#factual moderator: report frequencies#
table(data3$cohort)
round(prop.table(table(data3$cohort)) * 100, 1)

#############################################################
#Analysis 1: main effects (H1-H3)#
lm1 <- lm(intention ~ fit + novelty + connection + gender + income, data = data3)
summary(lm1)

#standardized beta (to rank the three strategies)#
lm1s <- lm(scale(intention) ~ scale(fit) + scale(novelty) + scale(connection)
           + gender + income, data = data3)
summary(lm1s)

#multicollinearity check: VIF < 5#
install.packages("car")
library(car)
vif(lm1)

#############################################################
#Analysis 2: moderation by generational cohort (H4a-H4c)#
#cohort is a nominal (factual) moderator -> split-sample regression (lecture 9)#
#Step 1: run the same regression separately for Gen Y and Gen Z#
lm2_geny <- lm(intention ~ fit + novelty + connection + gender + income,
               data = subset(data3, cohort == 0))
summary(lm2_geny)   # Gen Y, n = 65
lm2_genz <- lm(intention ~ fit + novelty + connection + gender + income,
               data = subset(data3, cohort == 1))
summary(lm2_genz)   # Gen Z, n = 231

#Step 2: test whether each coefficient differs between the two groups#
#t = (b_GenZ - b_GenY) / sqrt(SE_GenZ^2 + SE_GenY^2)  (Paternoster et al., 1998)#
coef_y <- summary(lm2_geny)$coefficients
coef_z <- summary(lm2_genz)$coefficients
iv <- c("fit", "novelty", "connection")
b_y  <- coef_y[iv, "Estimate"];   se_y <- coef_y[iv, "Std. Error"]
b_z  <- coef_z[iv, "Estimate"];   se_z <- coef_z[iv, "Std. Error"]
z <- (b_z - b_y) / sqrt(se_y^2 + se_z^2)
p <- 2 * (1 - pnorm(abs(z)))
compare <- data.frame(b_GenY = round(b_y, 3), SE_GenY = round(se_y, 3),
                      b_GenZ = round(b_z, 3), SE_GenZ = round(se_z, 3),
                      z = round(z, 2), p = round(p, 3))
compare   # fit -0.63, novelty -4.27, connection -0.59
#H4a supported if fit: b_GenY > b_GenZ and p < .05#
#H4b supported if novelty: b_GenZ > b_GenY and p < .05#
#H4c supported if connection: b_GenZ > b_GenY and p < .05#

#robustness check: pooled regression with cohort interaction terms#
lm2_int <- lm(intention ~ (fit + novelty + connection) * cohort + gender + income,
              data = data3)
summary(lm2_int)

#############################################################
#Analysis 3: mediation by brand preference (H5a-H5c)#
#controls: gender, cohort and income#
library(lavaan)
m3 <- 'preference ~ a1*fit + a2*novelty + a3*connection + gender + cohort + income
       intention  ~ c1*fit + c2*novelty + c3*connection + b*preference + gender + cohort + income
       a1b := a1*b
       a2b := a2*b
       a3b := a3*b
       a1bc1 := a1*b*c1
       a2bc2 := a2*b*c2
       a3bc3 := a3*b*c3'

set.seed(123)   
sem3 <- sem(m3, data = data3, se = "bootstrap", bootstrap = 5000)   
summary(sem3, standardized = TRUE, rsquare = TRUE)

#95% bootstrap CI for indirect effects (significant if CI excludes 0)#
pe3 <- parameterEstimates(sem3, boot.ci.type = "perc", level = 0.95)
subset(pe3, op == ":=")
#mediation type (ZLC 2010):#
#a*b sig. & c not sig. -> indirect-only (full) mediation#
#a*b sig. & c sig. & a*b*c > 0 -> complementary (partial) mediation#
#a*b sig. & c sig. & a*b*c < 0 -> competitive mediation#
#a*b not sig. -> no mediation#
