

###***DAY 26 P-values
## ================= Part 1: p-values =========================
## ---- H0: beta = 0: read p from the table (Example 4.3) ----
data("gpa1")
reg <- lm(colGPA ~ hsGPA + ACT + skipped, data = gpa1)
s <- summary(reg)$coefficients
s
p_skipped <- s[4,4]   # p-value for skipped   (hint: s[row, column])
p_ACT <- s[3,4]       # p-value for ACT
## skipped: reject at 5%? at 1%?             ANSWER: the p-value is smaller than both so **REJECT**
## ACT: reject at 5%? at 1%?                 ANSWER: the p-value is bigger than both so **FAIL TO REJECTt** 



## ---- H0: beta = 1: build p by hand (Example 4.4) ----
data("campus")
reg <- lm(log(crime) ~ log(enroll), data = campus)
s <- summary(reg)$coefficients
s
t_enroll <- (s[2,1] - 1) / s[2,2]   # t for H0: beta = 1
p_enroll <- 2 * (1 - pt(abs(t_enroll), df = nrow(campus) - 1 - 1))   # two-sided p-value   (hint: 2 * (1 - pt(...)))
## Reject at 5%? at 1%?                      ANSWER:



## ================= Part 2: confidence intervals =============
## ---- Example 4.5 again: hprice2 ----
data("hprice2")
reg <- lm(log(price) ~ log(nox) + log(dist) + rooms + stratio, data = hprice2)
alpha = 0.05
ci <- confint(reg, level = 1 - alpha)    #could also be (level = .95)      # 95% CI for every coefficient   (hint: confint(reg, level = ...))
ci
## Is -1 inside the log(nox) CI? Reject H0: beta = -1 at 5%?   ANSWER: FTR
## Is 0 inside? Reject H0: beta = 0 at 5%?                     ANSWER: REJECT



##***Day 24 one and two sided tests
## ---- Example 4.1: is the return to experience positive? ----
## H0: beta = 0 vs H1: beta > 0 for exper
data("wage1")
reg <- lm(log(wage) ~ educ + exper + tenure, data = wage1)
s <- summary(reg)$coefficients
s
t_exper <- s[3,3]     # t value for exper   (hint: s[row, column])
alpha <- 0.05
c_05 <- qt(1 - alpha, df = nrow(wage1) - 3 - 1)        # 5% critical value   (hint: df = reg$df.residual)
c_01 <- qt(1 - alpha, df = nrow(wage1) - 3 - 1)        # 1% critical value


## ---- Example 4.2: do larger schools do worse? ----
## H0: beta = 0 vs H1: beta < 0 for enroll
data("meap93")
reg <- lm(math10 ~ totcomp + staff + enroll, data = meap93)
s <- summary(reg)$coefficients
s
t_enroll <- s[4,3]    # t value for enroll
c_left <- qt(alpha, df = nrow(meap93) - 3 - 1)      # 5% critical value   (hint: which tail?)









##*** PROBLEM SETS 14 & 15***###

# confidence level
betajhat +- c * se(betajhat)

#critical value
alpha <- 
c <- qt(1 - alpha / 2, df)
qt(0.975, df = 38)



# Finding the upper and lower bounds of a confidence interval
# confidence interval: 90%	qt(0.95, df) ,  95%	qt(0.975, df) , 99%	qt(0.995, df)
c <- qt(0.995, df = 21)

upperbound <- betajhat + c * se(betajhat)
lowerbound <- betajhat - c * se(betajhat)
##Upperbound
round(0.23 + qt(0.975, df = 28)*1.68, 2)
##Lowerbound
round(0.23 - qt(0.975, df = 28)*1.68, 2)



# Find the 2-sided p-value of a regression
library(wooldridge)
reg <- lm(log(salary) ~ log(sales) + log(mktval) + ceoten, data = ceosal2)
summary(reg)$coefficients

# What does the confidence interval say about Hzero?
confint(reg, level = 0.99)
  #this is giving the upper and lower bounds, so is zero in there? if so FTR          


# Find the t-statistic .02 is the null betaj
summary(reg)
b <- summary(reg)$coefficients["log(sales)", 1]
se <- summary(reg)$coefficients["log(sales)", 2]
tvalue <- (b - .02 / se 

# Find the 2-sided p-value for the test when null does not = 0 (using problem before)
t <- (b - 0.2)/se
p_value <- 2 * (1 - pt(abs(t), df = reg$df.residual))

# Find the lower bound of a 95% confidence interval
confint(reg, level = 0.95)
confint(reg, level = 0.95)["log(sales)", 1]
b - qt(0.975, df = reg$df.residual)*se


reg <- lm(sleep ~ totwrk + educ + age, data = sleep75)
summary(reg)$coefficients          
# find the critical value (left-tailed so negative, if right-tailed then positive)
qt(0.05, df = reg$df.residual) #this is for a one sided test
qt(0.975, df = 702)

df = reg$df.residual #this is for the two-sided test at 5%

# Find the critical value (soda and race example)
reg <- lm(log(psoda) ~ prpblck + log(income) + prppov, data = discrim)
summary(reg)$coefficients
df = reg$df.residual
qt(0.995, df=)


#Find the t-statistic when the hypothesis does not equal 0
reg <- lm(log(price) ~ log(assess), data = hprice1)
summary(reg)
#from the log(assess) column
(estimate - 1) / std. error

#Degrees of Freedom
n = number of observations used in the regression
k = number of independent variables (excluding the intercept)
1 = accounts for the intercept

reg <- lm(sleep ~ totwrk + educ + age, data = sleep75)
n <- nrow(sleep75) 
k <- 3    #number of independent variables
df <- n - k - 1
df


# Critical values at 5% (find using the df)
  #Left-tailed
qt(0.05, df = 702)
  #Right-tailed
qt(0.95, df = 29)
  #Two-sided
qt(0.975, df = 702)


#***Group Review
If the sample were approximately 4 times as large, with SST1 4 times as large and R1^2
unchanged,what would sd( ˆβ1) be?
  
# Regression then find, a)Standard error, b)Rj^2, then c)se(betajhat)
#a)
reg <- lm(colGPA ~ hsGPA + ACT, data = gpa1)
SSR <- sum(reg$residuals^2)
df <- reg$df.residual
sigma <- sqrt(SSR/df)
sigma
summary(reg)$sigma

#b)
reg2 <- lm(ACT ~ hsGPA, data = gpa1)
R2 <- summary(reg2)$r.squared
R2

#c)
SST <- sum((gpa1$ACT - mean(gpa1$ACT))^2)
sigma / sqrt(SST * (1 - R2))
summary(reg)$coefficients[3, 2]


#Predictions from log models
#What is the predicted hourly wage with numbers for variables
reg <- lm(log(wage) ~ educ + exper + tenure, data = wage1)
b0 <- reg$coefficients[1]
b1 <- reg$coefficients[2]
b2 <- reg$coefficients[3]
b3 <- reg$coefficients[4]

exp(b0 + b1*12 + b2*10 + b3*2)

#Predicted salary with sales (this has both log-log and log-level)
reg <- lm(log(salary) ~ log(sales) + roe, data = ceosal1)
b0 <- reg$coefficients[1]
b1 <- reg$coefficients[2]
b2 <- reg$coefficients[3]

exp(b0 + b1*log(5000) + b2*15)

exp(b0 + b1*log(5000) + b2*15) * 1000 #to make sure its the right units


#Omitted Variable Bias, ability raises wages, and it is positively (but not perfectly) correlated with education.
#a) does MLR 3 or 4 fail?
Because ability is included in the error term \(U\) and is positively correlated with education, the error term is correlated with the independent variable. Therefore, MLR4 fails.
#b) Biased up or down?
biased up because ability has a positive affect on both wages and education

#a) what is bias of b1 if "" is omitted?
b2*S1 gives the bias, positive is upward and negative is downward
#b) calculate omitted variable bias
reg1 <- lm(wage ~ educ + exper, data = wage1)
#extract coefficient on omitted variable exper
b2 <- reg1$coefficients[3]
#run the aux regression
reg2 <- lm(exper ~ educ, data = wage1)
#extract the slope
d1 <- reg2$coefficients[2]
#calculate the bias
b2 * d1

#Effect of omitted variable on Y	  Relationship between omitted variable and X	    Bias
Positive	Positive	Upward
Positive	Negative	Downward
Negative	Positive	Downward
Negative	Negative	Upward



#Conditional Sample Mean married
mean(wage1$wage[wage1$married == 1])
#Mean hourly wage of unmarried
mean(wage1$wage[wage1$married == 0])
#What does this mean?
The mean of a dummy variable represents the proportion of observations that equal 1. Convert to a percentage

##*** LOOK AT QUIZ 11
