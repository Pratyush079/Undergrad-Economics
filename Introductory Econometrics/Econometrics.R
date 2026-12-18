# Importing the data
library(readxl)
data <- read_excel("Desktop/Econometrics Project/Data.xlsx", 
                    sheet = "Data")

# Deviation of Investment Price Level in 1996
library(tidyverse)
data <- data %>% 
  mutate(PPI96 = PLI1996 - mean(PLI1996))

# Absolute Deviation of Investment Price Level in 1996
data <- data %>% 
  mutate(PPIDEV96 = abs(PLI1996 - mean(PLI1996)))

# Correlation matrix
cor(data[,4:10])

#  Regression - World Governance Indicators

# G_PCI = alpha + beta_1*log(GDP1996) + beta_2*SEC1996 + beta_3*PRIM1996 + beta_4*GOVTC 
# + beta_5*PPIDEV96 + error

model1 <- lm(G_PCI ~ log(GDP1996) + SEC1996 + PRIM1996 + GOVTC + PPIDEV96 ,data = data)
summary(model1)


# G_PCI = alpha + beta_1*log(GDP1996) + beta_2*SEC1996 + beta_3*PRIM1996 + beta_4*GOVTC 
# + beta_5*PPIDEV96 + beta_6*REVN + beta_7*ASSN + error
model2 <- update(model1, .~. + REVN + ASSN)
summary(model2)

# G_PCI = alpha + beta_1*log(GDP1996) + beta_2*SEC1996 + beta_3*PRIM1996 + beta_4*GOVTC 
# + beta_5*PPIDEV96 +  beta_6*WGI + error

model3 <- update(model1, .~. + WGI)
summary(model3)

# G_PCI = alpha + beta_1*log(GDP1996) + beta_2*SEC1996 + beta_3*PRIM1996 + beta_4*GOVTC 
# + beta_5*PPIDEV96 + beta_6*REVN + beta_7*ASSN + beta_8*WGI + error
model4 <- update(model2, .~. + WGI)
summary(model4)

# G_PCI = alpha + beta_1*log(GDP1996) + beta_2*SEC1996 + beta_3*PRIM1996 + beta_4*GOVTC 
# + beta_5*PPIDEV96 + beta_6*REVN + beta_7*ASSN + beta_8*RIOT + beta_9*PURGE + error

model5 <- update(model1, .~. + REVN + ASSN + RIOT + PURGE)
summary(model5)

# G_PCI = alpha + beta_1*log(GDP1996) + beta_2*SEC1996 + beta_3*PRIM1996 + beta_4*GOVTC 
# + beta_5*PPIDEV96 + beta_6*REVN + beta_7*ASSN + beta_8*RIOT + beta_9*PURGE + 
#  beta_10*WGI  + error

model6 <- update(model5, .~. + WGI)
summary(model6)

qt(0.05,88)
# Regression - Property Rights
# G_PCI = alpha + beta_1*log(GDP1996) + beta_2*SEC1996 + beta_3*PRIM1996 + beta_4*GOVTC 
# + beta_5*PPIDEV96 +  beta_6*PROP + error
model7 <- update(model1, .~. + PROP)
summary(model7)

# G_PCI = alpha + beta_1*log(GDP1996) + beta_2*SEC1996 + beta_3*PRIM1996 + beta_4*GOVTC 
# + beta_5*PPIDEV96 + beta_6*REVN + beta_7*ASSN + beta_8*PROP + error
model8 <- update(model2, .~. + PROP)
summary(model8)

# G_PCI = alpha + beta_1*log(GDP1996) + beta_2*SEC1996 + beta_3*PRIM1996 + beta_4*GOVTC 
# + beta_5*PPIDEV96 + beta_6*REVN + beta_7*ASSN + beta_8*RIOT + beta_9*PURGE + 
#  beta_10*PROP  + error
model9 <- update(model5, .~. + PROP)
summary(model9)

# Regression - World Governance Indicator and Freedom House Index
# G_PCI = alpha + beta_1*log(GDP1996)
fit1 <- lm(G_PCI ~ log(GDP1996),data = data)
summary(fit1)

# G_PCI = alpha + beta_1*log(GDP1996) + beta_2*FREE
fit2 <- update(fit1, .~. + FREE)
summary(fit2)

# G_PCI = alpha + beta_1*log(GDP1996) + beta_2*WGI
fit3 <- update(fit1, .~. + WGI)
summary(fit3)

# G_PCI = alpha + beta_1*log(GDP1996) + beta_2*WGI + beta_3*FREE
fit4 <- update(fit3, .~. + FREE)
summary(fit4)

qt(0.05,87)
# Regression - Property Rights and Freedom House Index

# G_PCI = alpha + beta_1*log(GDP1996) + beta_2*PROP
fit5 <- update(fit1, .~. + PROP)
summary(fit5)

# G_PCI = alpha + beta_1*log(GDP1996) + beta_2*PROP + beta_3*FREE
fit6 <- update(fit5, .~. + FREE)
summary(fit6)

# Regression - Investment and WGI

# INV = alpha + beta_1*beta_1*log(GDP1996) + beta_2*SEC1996 + beta_3*PRIM1996 + beta_4*GOVTC 
# + beta_5*PPIDEV96 +beta_6*REVN + beta_7*ASSN + beta_8*RIOT + beta_9*PURGE + error
lm1 <- lm(INV ~ log(GDP1996) + SEC1996 + PRIM1996 + GOVTC+ PPIDEV96 +
            REVN + ASSN + PURGE + RIOT,data = data)
summary(lm1)

# INV = alpha + beta_1*beta_1*log(GDP1996) + beta_2*SEC1996 + beta_3*PRIM1996 + beta_4*GOVTC 
# + beta_5*PPIDEV96 + beta_6*REVN + beta_7*ASSN + beta_8*RIOT + beta_9*PURGE +
# beta_10*WGI + error
lm2 <- update(lm1,.~. + WGI)
summary(lm2)

# # INV = alpha + beta_1*beta_1*log(GDP1996) + beta_2*SEC1996 + beta_3*PRIM1996 + beta_4*GOVTC 
# + beta_5*PPIDEV96 + beta_6*WGI + error
lm3 <- update(lm2,.~. - REVN - ASSN  - PURGE - RIOT)
summary(lm3)
qt(0.05,84)
# Regression - Investment and Property Rights
# INV = alpha + beta_1*log(GDP1996) + beta_2*SEC1996 + beta_3*PRIM1996 + beta_4*GOVTC 
# + beta_5*PPIDEV96 + beta_6*REVN + beta_7*ASSN + beta_8*RIOT + beta_9*PURGE +
# beta_10*WGI + error
lm4 <- update(lm1,.~. + PROP)
summary(lm4)

# INV = alpha + beta_1*log(GDP1996) + beta_2*SEC1996 + beta_3*PRIM1996 + beta_4*GOVTC 
# + beta_5*PPIDEV96 + beta_6*WGI + error
lm5 <- update(lm4,.~. - REVN - ASSN  - PURGE - RIOT)
summary(lm5)


# Investment, Gastil Index and WGI
# INV = alpha + beta_1*log(GDP1996) + beta_2*PPI96 + beta_3*FREE + error
lm6 <- lm(INV ~ log(GDP1996) + FREE + PPI96, data = data)
summary(lm6)

# INV = alpha + beta_1*log(GDP1996) + beta_2*PPI96 + beta_3*WGI + error
lm7 <- update(lm6,.~. - FREE + WGI)
summary(lm7)
qt(0.05,86)
# INV = alpha + beta_1*log(GDP1996) + beta_2*PPI96 + beta_3*WGI + beta_3*FREE + error
lm8 <- update(lm6,.~. + WGI)
summary(lm8)

# Investment, Gastil Index and Property Rights
# INV = alpha + beta_1*log(GDP1996) + beta_2*PPI96 + beta_3*PROP + error
lm9 <- update(lm6,.~. - FREE + PROP)
summary(lm9)

# INV = alpha + beta_1*log(GDP1996) + beta_2*PPI96 + beta_3*PROP + beta_3*FREE + error
lm10 <- update(lm6,.~. + PROP)
summary(lm10)

install.packages("stargazer")
library(stargazer)

stargazer(lm1,lm2,type = 'text')

write.xlsx(data,"/Users/Pratysuh/Documents/DATA_SHEET.xlsx",sheetName = "Sheet1")
