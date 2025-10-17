install.packages("vsd")

install.packages("AER")
library(AER)

View(data.red)

#model.lp.6 <- lm(atchctr ~ Revolt*military + lang.2 + parents.ru + blgetmg +
#brncntr + gndr + agea + domicil + lang.maj + lrscale + eisced + factor(cntry), data = data.red)
#summary(model.lp.6)

# Perform IV regression

data.red$parents.ru <- ifelse(data.red$fr.RU == 1 & data.red$mo.RU == 1, 2,
                              ifelse(data.red$fr.RU == 1 | data.red$mo.RU == 1, 1, 0))
data.red$parents.ru <- ifelse(data.red$parents.ru == "2", 1, 0)
data.red$parents.ru <- ifelse(data.red$parents.ru == "1", 1, 0)
View(data.red)

#Corelation between key variables  
cor(data.red$atchctr, data.red$military, method = c("pearson", "kendall", "spearman"))
cor.test(data.red$atchctr, data.red$military, method = c("pearson", "kendall", "spearman"))

cor(data.red$atchctr, data.red$lang.1, method = c("pearson", "kendall", "spearman"))
cor.test(data.red$atchctr, data.red$lang.1, method = c("pearson", "kendall", "spearman"))

cor(data.red$atchctr, data.red$lang.2, method = c("pearson", "kendall", "spearman"))
cor.test(data.red$atchctr, data.red$lang.2, method = c("pearson", "kendall", "spearman"))

cor(data.red$lang.2, data.red$parents.ru, method = c("pearson", "kendall", "spearman"))
cor.test(data.red$lang.2, data.red$parents.ru, method = c("pearson", "kendall", "spearman"))

cor(data.red$lang.1, data.red$parents.ru, method = c("pearson", "kendall", "spearman"))
cor.test(data.red$lang.1, data.red$parents.ru, method = c("pearson", "kendall", "spearman"))

#Cleaning 
#data_military <- subset(data.red, military == 1)
#data_military <- subset(data_military, brncntr  == 1)
#data_military <- subset(data_military, brncntr  == 1)
#View(data_military)

#data_none <- subset(data.red, military == 0)
data.red <- subset(data.red, brncntr  == 1)
View(data_none)

#Discriptive statistics 
install.packages("tidyverse")
library(tidyverse)
#VD
mean(data.red$atchctr)
median(data.red$atchctr)
range(data.red$atchctr)
var(data.red$atchctr)
sd(data.red$atchctr)
IQR(data.red$atchctr)

#RV
mean(data.red$agea)
median(data.red$agea)
range(data.red$agea)
var(data.red$agea)
sd(data.red$agea)
IQR(data.red$agea)

library(ggplot2)

age.ds <-  ggplot(data.red, aes(x = agea)) +
  geom_histogram(binwidth = 2, fill = 'blue', color = 'black') +
  labs(title = 'Histogram of age distribution', x = 'Age', y = 'Frequency')+
  theme_minimal()

mean(data.red$domicil)
median(data.red$domicil)
range(data.red$domicil)
var(data.red$domicil)
sd(data.red$domicil)
IQR(data.red$domicil)

unique_categories <- unique(data.red$domicil)

# Count the number of unique categories
num_unique_categories <- length(unique_categories)

unique_categories
num_unique_categories

category_counts <- table(data.red$domicil)

category_counts

domicil.ds <-  
ggplot(data.red, aes(x = as.factor(domicil))) +
  geom_bar(fill = 'magenta', color = 'black') +
  labs(title = 'Frequency of Categories', x = 'Domicil', y = 'Count') +
  scale_x_discrete(labels = c('1' = 'Big City', '2' = 'Outskirts', '3' = 'Small Town', '4' = 'Village', '5' = 'Farm'))+
  theme_minimal()

mean(data.red$lrscale)
median(data.red$lrscale)
range(data.red$lrscale)
var(data.red$lrscale)
sd(data.red$lrscale)
IQR(data.red$lrscale)

ls.ds <-  ggplot(data.red, aes(x = as.factor(lrscale))) +
  geom_bar(fill = 'red', color = 'black') +
  labs(title = 'Histogram of left - right distribution', x = 'Left - right scale (0 - 10)', y = 'Frequency') +
  scale_x_discrete(labels = c('1', '2', '3', '4', '5', '6', '7', '8', '9', '10')) +
  theme_minimal()

mean(data.red$eisced)
median(data.red$eisced)
range(data.red$eisced)
var(data.red$eisced)
sd(data.red$eisced)
IQR(data.red$eisced)

ds.edu <-
ggplot(data.red, aes(x = as.factor(eisced))) +
  geom_bar(fill = 'green', color = 'black') +
  labs(title = 'Histogram of eucation distribution', x = 'Education', y = 'Frequency') +
  scale_x_discrete(labels = c('1', '2', '3', '4', '5', '6', '7')) +
  theme_minimal()


# Plot with custom box and text
text <- "1: less than lower secondary\n2: lower secondary\n3: lower tier upper secondary\n4: upper tier upper secondary\n5: advanced vocational, sub-degree\n6: lower tertiary education, BA level\n7: MA level"
x_position <- 0.05
y_position <- 6.5

# Plot with custom box and text
edi.ds <- ggplot(data.red, aes(x = as.factor(eisced))) +
  geom_bar(fill = 'green', color = 'black') +
  labs(title = 'Histogram of Education Distribution', x = 'Education', y = 'Frequency') +
  scale_x_discrete(labels = c('1', '2', '3', '4', '5', '6', '7')) +
  theme_minimal() +
  annotate("text", x = 0.5, y = max(table(data.red$eisced)) + 1, label = text, vjust = 1, hjust = 0, size = 3) +  # Adjust font size here
  theme(axis.text.x = element_text(angle = 0, hjust = 1), text = element_text(size = 14))

data.red$gndr <- factor(data.red$gndr, labels = c("male", "female"))

# Create the ggplot object with figure name
gndr.ds <-  ggplot(data.red, aes(x = gndr)) +
  geom_bar(fill = 'pink', color = 'black') +
  labs(title = 'Frequency of Gender', x = '', y = 'Count') +  # Remove x-axis label
  scale_x_discrete(labels = c("male", "female")) +
  theme_minimal()

category_counts <- table(data.red$military)
category_counts 

ru.1.ds <-
  ggplot(data.red, aes(x = lang.1)) +
  geom_bar(fill = 'navyblue', color = 'black') +
  labs(title = 'Frequency of Russian language', x = '1st Russian, small bar (586 obs)', y = 'Count') +
  scale_x_discrete(labels = c("no", "1st language Russian(586)")) +
  theme_minimal()

ru.2.ds <-
  ggplot(data.red, aes(x = lang.2)) +
  geom_bar(fill = 'cyan', color = 'black') +
  labs(title = 'Frequency of Russian language', x = '2nd language Russian(246 obs)', y = 'Count') +
  scale_x_discrete(labels = c("no", "2nd language Russian(246 obs)")) +
  theme_minimal()

ru.pr.ds <-
  ggplot(data.red, aes(x = parents.ru)) +
  geom_bar(fill = 'cyan4', color = 'black') +
  labs(title = 'Frequency of parents of Russian origine', x = 'At least one parent Russian(207 obs)',
       y = 'Count') +
  scale_x_discrete(labels = c("no", "At least one parent Russian(207 obs)")) +
  theme_minimal()

  sum.one
sum_zeros

#milit <-
  ggplot(data.red, aes(x = military)) +
  geom_bar(fill = 'coral', color = 'black') +
  labs(title = 'Frequency of military installements', x = 'no-affected 3559 obs to 7018 affected obs',  
       y = 'Count') +
  scale_x_discrete(labels = c("no", "At least one parent Russian(207 obs)")) +
  theme_minimal()

  mean(data.red$)
  median(data.red$parents.ru)
  range(data.red$parents.ru)
  var(data.red$parents.ru)
  sd(data.red$parents.ru)
  IQR(data.red$military)

# Assuming your data frame is named data.red and control variables are control1 and control2
iv_model <- ivreg(atchctr ~ lang.1 + blgetmg + gndr + agea + domicil + lrscale + eisced + factor (cntry)|
                      parents.ru + blgetmg + gndr + agea + domicil + lrscale + eisced + factor (cntry),
                    data = data.red) 
first_stage <- lm(lang.2 ~ parents.ru + military + blgetmg + gndr + agea + domicil + lrscale + eisced + factor(cntry), data = data.red)
summary(first_stage)

summary(iv_model, diagnostics=TRUE)$diagnostics
summary(iv_model.2, diagnostics=TRUE)$diagnostics
  
iv_model.2 <- ivreg(atchctr ~ lrscale + gndr + agea + domicil + eisced + factor (cntry)|
                      parents.ru + blgetmg + gndr + agea + domicil + eisced + factor (cntry),
                    data = data.red)



hansen(iv_model)

library(plm)
phtest(iv_model)

vif(iv_model)

ggcorr(data.red, label=TRUE, label_round = 2)

library(sandwich)
library(lmtest)
coeftest(iv_model, vcov = vcovHC(iv_model, type = "HC0"))


models.n <- list(iv_model, iv_model.2, iv_model.m)
screenreg(models.n, 
          include.loglik = FALSE, 
          include.deviance = FALSE) 

# Fit the IV regression model
iv_model <- ivreg(atchctr ~ lang.1 + blgetmg + gndr + agea + domicil + lrscale + eisced + factor (cntry)|
                    parents.ru + blgetmg + gndr + agea + domicil + lrscale + eisced + factor (cntry),
                  data = data_military)

summary(iv_model, diagnostics=TRUE)$diagnostics
library(sandwich)
library(lmtest)

# Obtain robust standard errors
coeftest(iv_model, vcov = vcovHC(iv_model, type = "HC1"))


iv_model.n <- ivreg(formula = atchctr ~ lang.1 + blgetmg + gndr + 
                      agea + domicil + lrscale + eisced + factor(cntry) | parents.ru + 
                      blgetmg + gndr + agea + domicil + lrscale + eisced + factor(cntry), 
                    data = data.red)
summary(iv_model.n, diagnostics=TRUE)

iv_model.2 <- ivreg(formula = atchctr ~ lang.2 + blgetmg + gndr + 
                           agea + domicil + lrscale + eisced + factor(cntry) | parents.ru + 
                           blgetmg + gndr + agea + domicil + lrscale + eisced + factor(cntry), 
                         data = data.red)
summary(iv_model, diagnostics=TRUE)


models.s <- list(iv_model.n, iv_model.2)
screenreg(models.s, 
          include.loglik = FALSE, 
          include.deviance = FALSE) 

htmlreg(models.s, 
        file = "models.lang", 
        custom.model.names = ,  
        custom.coef.names = ,
        include.loglik = FALSE,
        include.deviance = FALSE,
        doctype = T, 
        inline.css = FALSE, 
        html.tag = T, 
        head.tag = T, 
        body.tag = T) 

library(car)
vif(iv_model.2)
vif(iv_model.2n)
alias(iv_model.2)


# Summary of the IV regression model
summary(iv_model)

results <- summary(iv_model, diagnostics=TRUE)
print(results)

library(haven)


# Summary of the model
summary(iv_model)

install.packages("plm")
library("plm")

results <- summary(iv_model, diagnostics=TRUE)
print(results)

screenreg(iv_model, 
          include.loglik = FALSE, 
          include.deviance = FALSE)
