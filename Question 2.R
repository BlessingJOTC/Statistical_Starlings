# Saves the gender pay gap data set to GenderPayGapData
# Change "UKGenderPayGapData2025to2026.csv" to whatever you've got it called on your device - make sure it's accessible by the program
GenderPayGapData <- read.csv("UKGenderPayGapData2025to2026.csv")

# Changes the type of the column EmployerSize from "character" to "factor"
GenderPayGapData$EmployerSize <- factor(GenderPayGapData$EmployerSize,
                                        levels = c("Less than 250", "250 to 499", "500 to 999", "1000 to 4999", "5000 to 19,999", "20,000 or more"),
                                        labels = c("Less than 250", "250 to 499", "500 to 999", "1000 to 4999", "5000 to 19,999", "20,000 or more"))
                                        
# "character" (before running the code above)
# "factor" (after running the code above)
class(GenderPayGapData$EmployerSize)
# Length - 11203, N.unique - 6, N.blank - 0, Min.nchar - 10, Max.nchar - 14
# Less than 250 - 445, 250 to 499 - 4827, 500 to 999 - 2872, 1000 to 4999 - 2446, 5000 to 19,999 - 546, 20,000 or more - 67
summary(GenderPayGapData$EmployerSize)

# ES stands for EmployerSize, to keep variable names short
# Stores all of the data for each company with 250 - 499 employess
ES250to499 <- GenderPayGapData[GenderPayGapData$EmployerSize == "250 to 499", ]

# Run this if you just want to have the hourly and median percent data stored instead
ES250to499 <- GenderPayGapData[GenderPayGapData$EmployerSize == "250 to 499", c("DiffMeanHourlyPercent", "DiffMedianHourlyPercent") ]



