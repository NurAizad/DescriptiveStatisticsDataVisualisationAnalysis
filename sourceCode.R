#--------Functions------------- 
findMode <- function(x) 
{
  ux <- unique(x) #eliminate/delete duplicate values
  return(ux[which.max(tabulate(match(x, ux)))])
  #match(x,ux) = dkt mana x is in ux
  #tabulate to find frequency mcm tabulate(c(1,2,2,3)) output is 1 2 1
}

findMultMode <- function(x) 
{
  ux <- unique(x)
  tab <- tabulate(match(x, ux))
  return(ux[tab == max(tab)])
}


findCV <- function(x)
{
  standardDev = sd(x)
  avg = mean(x)
  cv = (standardDev/avg) * 100
  roundedCV <- round(cv,4)
  return(roundedCV)
}

#--------Find file------------- 
setwd("C:/Users/User/Documents/MMU/Stats/Assignment")
data <- read.csv("Maternal_Health_Risk_Augmented.csv")

#--------Haemoglobin Statistics------------- 
mean_haemo <- round(mean(data$hemoglobin_g_dL),4)
median_haemo <- round(median(data$hemoglobin_g_dL),4)
mode_haemo <- findMultMode(data$hemoglobin_g_dL)

cat ("Mean: ",mean_haemo,
     "\nMedian: ",median_haemo,
     "\nMode: ",mode_haemo)


sd_haemo <- round(sd(data$hemoglobin_g_dL),4)
var_haemo <- round(var(data$hemoglobin_g_dL),4)
range_haemo <- round(diff(range(data$hemoglobin_g_dL)),4)
cv_haemo <-findCV(data$hemoglobin_g_dL)

cat("Standard Deviation: ", sd_haemo,
    "\nVariance: ", var_haemo,
    "\nRange: ", range_haemo,
    "\nCoefficient of Variance: ", cv_haemo)


quartile_haemo <- quantile(data$hemoglobin_g_dL, probs = c(0.25,0.5,0.75))
IQR_haemo <- IQR(data$hemoglobin_g_dL)

cat("Quartiles 1,2,3: ", quartile_haemo,
    "\nInterquartile Range: ", IQR_haemo)

#--------Sleep Duration Statistics------------- 
mean_sleep <- round(mean(data$sleep_hours),4)
median_sleep <- round(median(data$sleep_hours),4)
mode_sleep <- findMultMode(data$sleep_hours)

cat ("Mean: ",mean_sleep,
     "\nMedian: ",median_sleep,
     "\nMode: ",mode_sleep)


sd_sleep <- round(sd(data$sleep_hours),4)
var_sleep <- round(var(data$sleep_hours),4)
range_sleep <- round(diff(range(data$sleep_hours)),4)
cv_sleep <-findCV(data$sleep_hours)

cat("Standard Deviation: ", sd_sleep,
    "\nVariance: ", var_sleep,
    "\nRange: ", range_sleep,
    "\nCoefficient of Variance: ", cv_sleep)


quartile_sleep <- quantile(data$sleep_hours, probs = c(0.25,0.5,0.75))
IQR_sleep <- IQR(data$sleep_hours)

cat("Quartiles 1,2,3: ", quartile_sleep,
    "\nInterquartile Range: ", IQR_sleep)

#--------Empirical Rule------------- 
avg <- mean(data$hemoglobin_g_dL)
standardDev <- sd(data$hemoglobin_g_dL)
totalRows <- length(data$hemoglobin_g_dL)

#68
firstPercentLower <- avg - standardDev
firstPercentHigher <- avg + standardDev

cat("68% of haemoglobin concentration for pregnant mothers is between",
    firstPercentLower, "g/dL and" ,firstPercentHigher, "g/dL")

#95
secPercentLower <- avg - (2*standardDev)
secPercentHigher <- avg + (2*standardDev)

cat("95% of haemoglobin concentration for pregnant mothers is between",
    secPercentLower, "g/dL and" ,secPercentHigher, "g/dL")

#99.7
thirdPercentLower <- avg - (3*standardDev)
thirdPercentHigher <- avg + (3*standardDev)

cat("99.7% of haemoglobin concentration for pregnant mothers is between",
    thirdPercentLower, "g/dL and" ,thirdPercentHigher, "g/dL")

#actual data
firstCount <- sum(data$hemoglobin_g_dL >= firstPercentLower &
                  data$hemoglobin_g_dL <= firstPercentHigher)
actualFirstPercentage <- firstCount / totalRows * 100

secondCount <- sum(data$hemoglobin_g_dL >= secPercentLower &
                     data$hemoglobin_g_dL <= secPercentHigher)
actualSecPercentage <- secondCount / totalRows * 100

thirdCount <- sum(data$hemoglobin_g_dL >= thirdPercentLower &
                     data$hemoglobin_g_dL <= thirdPercentHigher)
actualThirdPercentage <- thirdCount / totalRows * 100

cat ("Proportion of data that falls within 1 standard deviation :",actualFirstPercentage,
     "\nProportion of data that falls within 2 standard deviation :",actualSecPercentage,
     "\nProportion of data that falls within 3 standard deviation :",actualThirdPercentage)

#--------ShapiroWilkTest------------- 
shapiro.test(data$hemoglobin_g_dL)

#--------Pearson Correlation------------- 
haemo <- data$hemoglobin_g_dL #y
sleep <- data$sleep_hours #x
n <- nrow(data)
print(n)

result = cor.test(haemo, sleep, method = "pearson")
print(result)

#--------Pearson Correlation (Manual cacluclation)------------- 
sumXY <- sum(sleep * haemo)
sumX <- sum(sleep)
sumXX <- sum(sleep**2)
sumY <- sum(haemo)
sumYY <- sum(haemo**2)

sXY <- sumXY - (sumX * sumY)/n
sXX <- sumXX - ((sumX)**2)/n
sYY <- sumYY - ((sumY)**2)/n

rXY <- sXY/(sqrt(sXX * sYY))

cat("Sxx: ", sXX,
    "\nSyy: ", sYY,
    "\nSxy: ", sXY,
    "\nr: ", rXY,
    "\nr^2: ", rXY**2)
