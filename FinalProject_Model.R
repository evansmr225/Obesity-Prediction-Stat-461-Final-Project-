#setwd("C:/Users/awday/OneDrive/Regression R")

cdc_data <- read.csv("PLACES__Local_Data_for_Better_Health,_County_Data,_2025_release_20261113.csv", header=T)

#Define Regions Based from States
northeast <- c("Connecticut", "Maine", "Massachusetts", "New Hampshire",
               "Rhode Island", "Vermont", "New Jersey", "New York", "Pennsylvania")
midwest <- c("Illinois", "Indiana", "Michigan", "Ohio", "Wisconsin",
             "Iowa", "Kansas", "Minnesota", "Missouri", "Nebraska",
             "North Dakota", "South Dakota")
south <- c("Delaware", "Florida", "Georgia", "Maryland", "North Carolina",
           "South Carolina", "Virginia", "West Virginia", "District of Columbia", "Alabama",
           "Kentucky", "Mississippi", "Tennessee", "Arkansas", "Louisiana",
           "Oklahoma", "Texas")
west <- c("Arizona", "Colorado", "Idaho", "Montana", "Nevada", "New Mexico",
          "Utah", "Wyoming", "Alaska", "California", "Hawaii", "Oregon",
          "Washington")
cdc_data$Region <- ifelse(cdc_data$StateDesc %in% northeast, "Northeast",
                          ifelse(cdc_data$StateDesc %in% midwest, "Midwest",
                                 ifelse(cdc_data$StateDesc %in% south, "South",
                                        ifelse(cdc_data$StateDesc %in% west, "West", NA))))
unique(cdc_data$StateDesc[is.na(cdc_data$Region)])

cdc_ageadj <- cdc_data[cdc_data$Data_Value_Type == "Age-adjusted prevalence",]

columns <- c("OBESITY","CSMOKING","BINGE", "LPA", "LACKTRPT", "EMOTIONSPT", "FOODSTAMP", "LONELINESS", "HOUSINSECU", "SHUTUTILITY", "FOODINSECU", "SLEEP")

cdc_ageadj <- cdc_ageadj[cdc_ageadj$MeasureId %in% columns,]

cdc_reshape <- reshape(cdc_ageadj,idvar=c("LocationID","Region","LocationName", "TotalPop18plus"), timevar="MeasureId", direction="wide")

cdc_final <- cdc_reshape[, c("LocationID", "Region", "LocationName", "TotalPop18plus", "Data_Value.OBESITY", "Data_Value.CSMOKING", "Data_Value.BINGE", "Data_Value.LPA", "Data_Value.LACKTRPT", "Data_Value.EMOTIONSPT", "Data_Value.FOODSTAMP", "Data_Value.LONELINESS", "Data_Value.HOUSINSECU", "Data_Value.SHUTUTILITY", "Data_Value.FOODINSECU", "Data_Value.SLEEP")]

cdc_final <- cdc_final[complete.cases(cdc_final), ]
# Convert total population 18 plus to numeric data type
cdc_final$TotalPop18plus <- as.numeric(gsub(",", "", as.character(cdc_final$TotalPop18plus)))

head(cdc_final)
nrow(cdc_final)

## Fitting Model

# convert region column to factor datatype
cdc_final$Region <- factor(cdc_final$Region)
# fit the model with only the intercept
fit_lower <- lm(Data_Value.OBESITY ~ 1, data = cdc_final)
# fit the model with all independent variables we are considering
fit_upper <- lm(
  Data_Value.OBESITY ~
    TotalPop18plus +
    Data_Value.CSMOKING +
    Data_Value.LPA +
    Data_Value.LACKTRPT +
    Data_Value.EMOTIONSPT +
    Data_Value.FOODSTAMP +
    Data_Value.LONELINESS +
    Data_Value.HOUSINSECU +
    Data_Value.SHUTUTILITY +
    Data_Value.FOODINSECU +
    Data_Value.SLEEP,
  data = cdc_final
)


# Fit the model using Akaike's Information Criterion
model <- step(fit_lower, scope=list(lower = fit_lower, upper=fit_upper), direction = "both", trace = 0)
summary(model)
install.packages("car")
library(car)
car::crPlots(model)
## Testing assumptions


# errors follow normal distribution
shapiro.test(resid(model))
qqnorm(resid(model))
qqline(resid(model), col = "red", lwd = 3)


# errors have constant variance and model is linear
plot(model, which=1)
# individual independent variables are linear


#Final Model
cdc_final$Region <- factor(cdc_final$Region)
poly_fit_lower <- lm(Data_Value.OBESITY ~ 1, data = cdc_final)
poly_fit_upper <- lm(
  Data_Value.OBESITY ~
    TotalPop18plus +
    Data_Value.CSMOKING +
    poly(Data_Value.CSMOKING, 2, raw=TRUE) +
    Data_Value.LPA +
    Data_Value.LACKTRPT +
    Data_Value.EMOTIONSPT +
    Data_Value.FOODSTAMP +
    Data_Value.LONELINESS +
    Data_Value.HOUSINSECU +
    Data_Value.SHUTUTILITY +
    Data_Value.FOODINSECU +
    Data_Value.SLEEP,
  data = cdc_final
)

poly_model <- step(fit_lower, scope=list(lower = poly_fit_lower, upper=poly_fit_upper), direction = "both", trace = 0)
summary(poly_model)

# errors follow normal distribution
shapiro.test(resid(poly_model))
qqnorm(resid(poly_model))
qqline(resid(poly_model), col = "red", lwd = 3)

# errors have constant variance and model is linear
lmtest::bptest(poly_model)
plot(poly_model, which=1)
plot(poly_model, which=3)
car::crPlots(poly_model)

#Check VIF of original poly_model
vif(poly_model)


# Create model with better multicollinearity
poly_fit_lower2 <- lm(Data_Value.OBESITY ~ 1, data = cdc_final)
poly_fit_upper2 <- lm(
  Data_Value.OBESITY ~
    TotalPop18plus +
    poly(Data_Value.CSMOKING, 2, raw=TRUE) +
    Data_Value.LPA +
    Data_Value.LACKTRPT +
    Data_Value.LONELINESS +
    Data_Value.SHUTUTILITY,
  data = cdc_final
)

poly_model2 <- step(fit_lower, scope=list(lower = poly_fit_lower2, upper=poly_fit_upper2), direction = "both", trace = 0)
summary(poly_model2)

# errors follow normal distribution
shapiro.test(resid(poly_model2))
qqnorm(resid(poly_model2))
qqline(resid(poly_model2), col = "red", lwd = 3)

# errors have constant variance and model is linear
lmtest::bptest(poly_model2)
plot(poly_model2, which=1)
plot(poly_model2, which=3)
car::crPlots(poly_model2)

#Test VIF
vif(poly_model2)

# Create squared smoking variable
cdc_final$CSMOKING_SQ <- cdc_final$Data_Value.CSMOKING^2

# Create multicollinearity matrix
cor_matrix <- cor(cdc_final[, c(
  "Data_Value.CSMOKING",
  "CSMOKING_SQ",
  "Data_Value.LPA",
  "TotalPop18plus",
  "Data_Value.LONELINESS",
  "Data_Value.SHUTUTILITY",
  "Data_Value.LACKTRPT"
)])

#Display Matrix
cor_matrix

