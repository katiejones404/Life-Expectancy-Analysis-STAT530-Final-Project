#BLANK SCRIPT
library(dplyr)

# Read the CSV file
# Remove all rows with any missing (NA or empty) values
data <- read.csv("../Data/LE-LDA.csv", stringsAsFactors = FALSE)
clean_data <- data %>%
  filter(if_all(everything(), ~ . != "" & !is.na(.)))
cat("Rows:", nrow(clean_data), "Cols:", ncol(clean_data), "\n")

head(clean_data)


# Using the built-in lda function in the MASS package
# for linear discriminant analysis:

library(MASS)

clean_data$Status <- as.factor(clean_data$Status)

lda_vars <- clean_data %>% select(	LifeExpectancy, 	AdultMortality,	Alcohol,	HepatitisB,
       Measles, 	 BMI, 	under5deaths,	Polio,	TotalExpenditure,	Diphtheria, 	 
       HIVAIDS,	GDP,	IncomeComp,	Schooling)

lda_data <- data.frame(Status = clean_data$Status, lda_vars)
dis <- lda(Status ~ ., data=lda_data)
dis

lda_pred <- predict(dis)
ld1 <- lda_pred$x[,1]


hist(ld1, breaks=30, probability=TRUE,
     main="LDA: Distribution of LD1", xlab="LD1",
     col="lightgray", border="white")
lines(density(ld1, na.rm = TRUE), lwd=2)
rug(ld1)
abline(v = tapply(ld1, lda_data$Status, mean), col = c("blue","red"), lwd=2, lty=2)
legend("topright", legend = paste(levels(lda_data$Status), "mean"), col=c("blue","red"), lty=2, bty="n")



