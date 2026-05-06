boxplot(data$hemoglobin_g_dL,
        main = "Boxplot of Haemoglobin (g/dL)",
        xlab = "Concentration of Haemoglobin (g/dL)",
        horizontal = TRUE,
        col = "red2")

hist(data$hemoglobin_g_dL,
     main = "Histogram of Haemoglobin (g/dL)",
     xlab = "Concentration of Haemoglobin (g/dL)",
     col = "red2",
     border = "black",
     breaks = "FD"
     )

boxplot(data$sleep_hours,
        main = "Boxplot of Sleep Hours",
        xlab = "Duration in Hours",
        horizontal = TRUE,
        col = "mediumslateblue")

hist(data$sleep_hours,
     main = "Histogram of Sleep Hours",
     xlab = "Duration in Hours",
     col = "mediumslateblue",
     border = "black",
     breaks = "FD"
)

qqnorm(data$hemoglobin_g_dL,
       main = "QQ-Plot of Haemoglobin (g/dL)",
       col = "red2",
       pch = 19)
qqline(data$hemoglobin_g_dL,
       col = "black",
       lwd = 2)

plot(data$sleep_hours, data$hemoglobin_g_dL,
     main = "Scatter Plot of Haemoglobin (g/dL) vs Sleep Hours",
     xlab = "Duration in Hours", 
     ylab = "Concentration of Haemoglobin (g/dL)",
     col = "darksalmon",
     pch=20)
linearModel <- lm(data$hemoglobin_g_dL~data$sleep_hours)

abline(linearModel,
       col="black",
       lwd=2)

