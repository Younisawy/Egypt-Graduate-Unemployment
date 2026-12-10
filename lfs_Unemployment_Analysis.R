library(haven)
Egypt_2024_LFS_HH_V1 <- read_sav("C:/Users/Youni/Downloads/Egypt 2024-LFS HH-V1.sav")

library(haven)
Egypt_2024_LFS_IND_V1 <- read_sav("C:/Users/Youni/Downloads/Egypt 2024-LFS IND-V1.sav")

summary(Egypt_2024_LFS_IND_V1)

##################################################Chosen HH########################33
Egypt_2024_LFS_HH_V1$sexhd
chosenHH<-Egypt_2024_LFS_HH_V1[,c("sexhd","caseser","mashd","indhd","sectorhd","totwaghd","empinchd","sempinchd","irrgwaghd","eduhd")]
summary(chosenHH)
factorz <- c("sexhd", "mashd", "indhd", "sectorhd")

chosenHH[factorz] <- lapply(chosenHH[factorz], as.factor)
summary(chosenHH)
nrow(chosenHH)
#########################################chosen IND#######################

chosenIND <- Egypt_2024_LFS_IND_V1[
  Egypt_2024_LFS_IND_V1$educ == 5,]
chosenIND <- subset(chosenIND, educ == 5)



summary(chosenIND)
chosenIND<-chosenIND[,c("age","caseser","sex","disabl","immigr","educ","certif"
                       ,"gradyr","pnum","rururb","unempdur","round","emps","prvwrk","mas","mas_d")]

summary(chosenIND)
factorzz<-c("sex","disabl","immigr","educ","certif"
            ,"pnum","rururb","round","emps","prvwrk","mas","mas_d")
###cant find type of school , voc and 
chosenIND[factorzz]<-lapply(chosenIND[factorzz],as.factor)

################cleaninggggg############################
################individual cleaning
summary(chosenIND)
colSums(is.na(chosenIND))

nrow(chosenIND)

summary(chosenIND)

table(chosenIND$certif)
########################################################
################HH cleaning#########################
summary(chosenHH)
colSums(is.na(chosenHH))
######we need to merge first then handle the missings###################
merged_data <- merge(chosenIND, chosenHH, 
                     by = "caseser", 
                     all.x = TRUE)
summary(merged_data)
nrow(merged_data)
######################################

################################



table(is.na(merged_data$totwaghd), merged_data$rururb)
table(is.na(merged_data$totwaghd), merged_data$sex)

table(is.na(merged_data$totwaghd), merged_data$sempinchd > 0)
table(is.na(merged_data$totwaghd), merged_data$empinchd > 0)
table(is.na(merged_data$totwaghd), merged_data$irrgwaghd > 0)

colSums(is.na(merged_data))
####This looks like mutually exclusive income categories.
#NA does NOT mean “missing data”
####It likely means “this income type does not apply”

##################################################################################redifining##########
merged_data$irrgwaghd_monthly <- merged_data$irrgwaghd * 30

# Define labels
mas_labels <- c(
  "100" = "Employed",
  "110" = "Employed but temporarily absent from work",
  "111" = "Sick leave / Ill",
  "112" = "Vacation / Official vacation",
  "113" = "Temporary stoppage of industry",
  "114" = "Travel",
  "115" = "Strike / Curfew",
  "120" = "Managing own properties",
  "130" = "Employed but temporarily unpaid",
  "131" = "Arranging to start paid or self-employment",
  "132" = "Waiting for start date of agreed work",
  "133" = "Waiting to have clients",
  "134" = "Unpaid leave for more than one year",
  "135" = "Waiting to return to previous job",
  "200" = "Unemployed",
  "210" = "Unemployed (ever worked, seeking job)",
  "220" = "Unemployed (never worked, seeking job)",
  "230" = "Unemployed (not seeking job)",
  "231" = "Awaiting recall to previous job",
  "232" = "Awaiting results of applications/interviews",
  "233" = "Unable to issue work permission due to political circumstances",
  "234" = "Unable to seek job due to closure or curfew",
  "235" = "In military service",
  "300" = "Homemaker",
  "310" = "Homemaker",
  "320" = "Housewife",
  "400" = "Student",
  "500" = "Pensioners / retired / disabled",
  "510" = "Pensioner",
  "520" = "Retired",
  "530" = "Disabled",
  "540" = "Unable to work",
  "550" = "Old",
  "560" = "Disabled / Old / Ill",
  "600" = "Others",
  "610" = "Out of labor force",
  "620" = "Discouraged unemployed",
  "630" = "Not working and not looking for job",
  "640" = "Have income / revenue / means",
  "650" = "In prison",
  "660" = "In hospital",
  "670" = "Landlord",
  "680" = "Family responsibilities",
  "999" = "Not stated"
)

# Apply labels
merged_data$mas_d <- factor(merged_data$mas_d,
                          levels = names(mas_labels),
                          labels = mas_labels)




merged_data$mas <- factor(
  merged_data$mas,
  levels = c(1,2,3,4,5,6,99),
  labels = c(
    "Employed",
    "Unemployed",
    "Homemaker",
    "Student",
    "Retired/disabled",
    "Others",
    "Not stated"
  )
)
colnames(merged_data)
merged_data$sex <- factor(
  merged_data$sex,
  levels = c(1, 2),
  labels = c("Male", "Female")
)

merged_data$disabl <- factor(
  merged_data$disabl,
  levels = c(0, 1),
  labels = c(
    "No",
    "Yes"
  )
)

merged_data$immigr <- factor(
  merged_data$immigr,
  levels = c(1, 2, 3),
  labels = c(
    "Immigrant (from abroad)",
    "Migrant (within the country)",
    "No"
  )
)
merged_data$educ <- factor(
  merged_data$educ,
  levels = c(1, 2, 3, 4, 5, 6, 99),
  labels = c(
    "None",
    "Primary / Lower secondary",
    "Secondary",
    "Post-secondary or equivalent",
    "University",
    "Postgraduate",
    "Not stated"
  )
)

merged_data$certif <- factor(
  merged_data$certif,
  levels = c(
    301, 302, 303, 304, 305, 306, 307, 309,
    401,
    514, 521, 522, 531, 532, 534, 538,
    542, 544, 546, 548, 552, 554, 558,
    562, 564, 572, 576, 581, 584, 586,
    614, 621, 622, 631, 632, 634, 638,
    642, 644, 646, 648, 652, 654, 658,
    662, 664, 672, 676, 681, 684, 685, 686,
    999999
  ),
  labels = c(
    "General Secondary",
    "Vocational Secondary – Agriculture",
    "Vocational Secondary – Commerce",
    "Vocational Secondary – Industrial",
    "Vocational Secondary – Nursing",
    "Other Vocational Secondary Education",
    "Other Secondary Education",
    "Secondary Education – Disabled",
    
    "Above Intermediate",
    
    "Teacher Training & Education Science",
    "Arts",
    "Humanities",
    "Social Sciences, Economics & Political Science",
    "Press, Media, Documents & Libraries",
    "Commercial & Business Administration",
    "Shari'a & Law",
    "Life Sciences",
    "Physical Sciences",
    "Mathematics & Statistics",
    "Informatics & Computer Science",
    "Engineering & Engineering Industries",
    "Manufacturing & Engineering",
    "Civil Architecture & Construction",
    "Agriculture",
    "Veterinary",
    "Health / Medicine / Dental / Pharmacy / Nursing",
    "Social Service",
    "Personal Services, Tourism & Hotels",
    "Transport, Maritime & Aviation Services",
    "Security Service",
    
    "Postgraduate – Teacher Training & Education Science",
    "Postgraduate – Arts",
    "Postgraduate – Humanities",
    "Postgraduate – Social Sciences, Economics & Political Science",
    "Postgraduate – Press, Media, Documents & Libraries",
    "Postgraduate – Commercial & Business Administration",
    "Postgraduate – Shari'a & Law",
    "Postgraduate – Life Sciences",
    "Postgraduate – Physical Sciences",
    "Postgraduate – Mathematics & Statistics",
    "Postgraduate – Informatics & Computer Science",
    "Postgraduate – Engineering & Engineering Industries",
    "Postgraduate – Manufacturing & Engineering",
    "Postgraduate – Civil Architecture & Construction",
    "Postgraduate – Agriculture",
    "Postgraduate – Veterinary",
    "Postgraduate – Health / Medicine / Dental / Pharmacy / Nursing",
    "Postgraduate – Social Service",
    "Postgraduate – Personal Services, Tourism & Hotels",
    "Postgraduate – Transport, Maritime & Aviation Services",
    "Postgraduate – Environment",
    "Postgraduate – Security Service",
    
    "Not stated"
  )
)

merged_data$rururb <- factor(
  merged_data$rururb,
  levels = c(0, 1, 2),
  labels = c(
    "Rural",
    "Urban",
    "Refugee camps"
  )
)

merged_data$sexhd <- factor(
  merged_data$sexhd,
  levels = c(1, 2),
  labels = c("Male", "Female")
)

merged_data$mashd <- factor(
  merged_data$mashd,
  levels = c(1, 2, 3, 4, 5, 6, 99),
  labels = c(
    "Employed",
    "Unemployed",
    "Homemaker (Housewife)",
    "Student",
    "Pensioners / Retired / Disabled",
    "Others",
    "Not stated"
  )
)

merged_data$sectorhd <- factor(
  merged_data$sectorhd,
  levels = c(1, 2, 3, 4, 5, 6, 99),
  labels = c(
    "Government",
    "Public sector",
    "Private sector",
    "Joint / Cooperative",
    "Foreign sector",
    "Other",
    "Not stated"
  )
)


merged_data$indhd <- factor(
  merged_data$indhd,
  levels = c(
    10, 20, 30, 40, 50,
    60, 70, 80, 90, 100,
    110, 120, 130, 140, 150,
    998, 999
  ),
  labels = c(
    "Agriculture, forestry and fishing",
    "Mining and quarrying",
    "Manufacturing",
    "Electricity, gas and water supply",
    "Construction",
    "Wholesale and retail trade",
    "Transportation and storage",
    "Accommodation and food service activities",
    "Information and communication",
    "Financial and insurance activities",
    "Real estate, professional and support service activities",
    "Public administration and defense",
    "Education",
    "Human health and social work activities",
    "Other activities",
    "Unspecified",
    "Not stated"
  )
)


merged_data$emps <- factor(merged_data$emps,
                      levels = c(1,2,3,4,5,6,99),
                      labels = c("Employee",
                                 "Employer",
                                 "Own-account, self-employed",
                                 "Contributing unpaid family worker",
                                 "Members of producers cooperatives",
                                 "Workers not classifiable by status",
                                 "Not stated"))


merged_data$prvwrk<-factor( merged_data$prvwrk,
                            levels=c(0,1,2,3),
                            labels= c("Never worked during the reference period",
                                      "Employed but previous job not reported",
                                      "Employed and reported a previous job",
                                      "Not working and reported a last held job"))
merged_data$eduhd <- factor(merged_data$eduhd,
                            levels = c(1, 2, 3, 4, 5, 6, 99),
                            labels = c("None",
                                       "Primary / Lower secondary",
                                       "Secondary",
                                       "Post-secondary or equivalent",
                                       "University",
                                       "Postgraduate",
                                       "Not stated"))
summary(merged_data$certif)
####################VIPP CHANGE IN AGEEE TO LESS THAN 40##############
#####Keep only university graduates to mid 60s that are unemployed #####
merged_data <- subset(merged_data, age <= 40 & mas== "Unemployed")
summary(merged_data)
nrow(merged_data)




######################excluding unused categories for different variables##############################
merged_data <- merged_data[!grepl("Postgraduate", merged_data$certif), ]

merged_data <- subset(merged_data, !grepl("Postgraduate", certif))
merged_data$certif <- droplevels(merged_data$certif)
merged_data$mas<-droplevels(merged_data$mas)
merged_data$mas_d <- droplevels(merged_data$mas_d)

summary(merged_data)

################redefining numerous levels###########33
merged_data$certif_group <- factor(
  merged_data$certif,
  levels = c(
    "Teacher Training & Education Science",
    "Arts",
    "Humanities",
    
    "Social Sciences, Economics & Political Science",
    "Press, Media, Documents & Libraries",
    "Shari'a & Law",
    "Social Service",
    
    "Commercial & Business Administration",
    "Personal Services, Tourism & Hotels",
    "Transport, Maritime & Aviation Services",
    "Security Service",
    
    "Life Sciences",
    "Physical Sciences",
    "Mathematics & Statistics",
    "Informatics & Computer Science",
    "Engineering & Engineering Industries",
    "Manufacturing & Engineering",
    "Civil Architecture & Construction",
    
    "Agriculture",
    "Veterinary",
    "Health / Medicine / Dental / Pharmacy / Nursing",
    
    "Not stated"
  ),
  labels = c(
    rep("Education & Humanities",3),
    
    rep("Social Sciences & Law",4),
    
    rep("Business & Services",4),
    
    rep("STEM",7),
    
    rep("Health & Agriculture",3),
    
    "Other / Not stated"
  )
)


merged_data$indhd_group <- factor(
  merged_data$indhd,
  levels = c(
    "Agriculture, forestry and fishing",
    "Mining and quarrying",
    
    "Manufacturing",
    "Electricity, gas and water supply",
    "Construction",
    
    "Wholesale and retail trade",
    "Accommodation and food service activities",
    
    "Transportation and storage",
    "Information and communication",
    
    "Financial and insurance activities",
    "Real estate, professional and support service activities",
    
    "Public administration and defense",
    "Education",
    "Human health and social work activities",
    
    "Other activities",
    "Unspecified",
    "Not stated"
  ),
  labels = c(
    rep("Primary sector",2),
    
    rep("Industry",3),
    
    rep("Trade & hospitality",2),
    
    rep("Transport & communication",2),
    
    rep("Finance & business",2),
    
    rep("Public services",3),
    
    rep("unspecified",3)
  )
)

##########################removing missing unemployment durations########################
sum(is.na(merged_data$unempdur))
merged_data <- merged_data[!is.na(merged_data$unempdur), ]
merged_data$rururb<-droplevels(merged_data$rururb)

nrow(merged_data)







###################wages fix#############################
merged_data$totwaghd[is.na(merged_data$totwaghd)] <- 0
merged_data$empinchd[is.na(merged_data$empinchd)] <- 0
merged_data$sempinchd[is.na(merged_data$sempinchd)] <- 0
merged_data$irrgwaghd_monthly[is.na(merged_data$irrgwaghd_monthly)] <- 0

merged_data$total_income <- 
  merged_data$totwaghd +
  merged_data$empinchd +
  merged_data$sempinchd +
  merged_data$irrgwaghd_monthly


#########################handelling missinsg in income#################
summary(merged_data$mashd)
aggregate(total_income~mashd,data = merged_data, mean)
table(merged_data$mashd,merged_data$total_income==0)
sum(merged_data$mashd == "Employed" & merged_data$total_income == 0, na.rm = TRUE)
merged_data$total_income[merged_data$mashd=="Employed"& merged_data$total_income==0]<-NA

summary(merged_data$total_income)

#####mice imputation#############


# Automatically detect missing values
library(mice)

# Impute total_income using mashd and sectorhd as predictors
impute <- mice(merged_data[, c("total_income","mashd","sectorhd","indhd","sexhd")], method = c("pmm","","","",""), m = 3, seed = 123)

# Replace total_income in your dataset with the completed values from the first imputed dataset
merged_data$total_income <- complete(impute, 1)$total_income



stripplot(impute, pch = 20, cex = 1.2)

######################################################################

merged_data$income_cat <- cut(
  merged_data$total_income,
  breaks = c(-Inf, 0, 3000, 6000, 10000, Inf),
  labels = c("No income", "Low", "Lower-middle", "Upper-middle", "High")
)
#######################zeros but employed ###########################


###########extract data################
write.csv(merged_data, "merged_data.csv")

getwd()





##########################unemployment duration fixes vipp
#####Unemployed individuals with missing unemployment duration##############


summary(merged_data)
merged_data$age_cat<-cut(
  merged_data$age,
  breaks = c(18, 25, 35, 45, 55, 66),
  labels = c("18-24", "25-34", "35-44", "45-54", "55-65"),
)
sum(!is.na(merged_data$unempdur))
table(merged_data$age_cat ,is.na(merged_data$unempdur))
table(merged_data$mas,is.na(merged_data$unempdur))
table(merged_data$mas_d,is.na(merged_data$unempdur))
table(merged_data$mas,merged_data$prvwrk)
table(merged_data$mas_d,merged_data$prvwrk)
table(merged_data$mas_d,merged_data$mas)
table(merged_data$prvwrk, is.na(merged_data$unempdur))
table(merged_data$emps, !is.na(merged_data$unempdur))







###################################missings###############################
colSums(is.na(merged_data))

summary(merged_data$total_income)
hist(merged_data$total_income, breaks = 50)

############################################################################################





#######################the checks required by Dr. Wafaa####################
summary(merged_data$total_income)

summary(chosenHH$sectorhd)

aggregate(total_income~mashd,data = merged_data, mean)

table(merged_data$mashd,merged_data$total_income==0)


summary(merged_data$disabl)

table(merged_data$round,is.na(merged_data$disabl))

table(merged_data$round,is.na(merged_data$immigr))


#################################round 4 data subset####################
round4_data <- subset(merged_data, round == 4)
summary(round4_data)
colSums(is.na(round4_data))

table(is.na(round4_data$indhd),is.na(round4_data$sectorhd))

table(round4_data$mashd!="Employed",is.na(round4_data$sectorhd))
colSums(is.na(round4_data))
table(merged_data$mashd!="Employed",is.na(merged_data$sectorhd))

colSums(is.na(merged_data))


table(is.na(merged_data$immigr),is.na(merged_data$disabl))



ncol(merged_data)




####################predesc adjustments################

merged_data$sectorhd[merged_data$sectorhd == "Not stated"] <- "Other" 
summary(merged_data$sectorhd)
merged_data$sectorhd <- droplevels(merged_data$sectorhd)
merged_data$eduhd <- droplevels(merged_data$eduhd)
############################################
###############################quantile regression######################################
#########################variables final redefinition############
merged_data$mashd<-droplevels(merged_data$mashd)
merged_data$mashd[merged_data$mashd == "Student"] <- "Others"
merged_data$sectorhd[is.na(merged_data$sectorhd)] <- "Other"


merged_data$employment_status_HH <- with(merged_data, {
  out <- rep("Not actively seeking work", length(mashd))  # default group
  
  out[mashd == "Employed" & sectorhd %in% c("Government", "Public sector")] <- "Public sector"
  out[mashd == "Employed" & sectorhd == "Private sector"] <- "Private sector"
  out[mashd == "Unemployed"] <- "Unemployed (actively seeking)"
  
  out
})
merged_data$employment_status_HH<-as.factor(merged_data$employment_status_HH)

merged_data$log_income <- log1p(merged_data$total_income) 
summary(merged_data$employment_status_HH)
summary(merged_data)
###############3proper redifinition of variables into binary ones############3
library(dplyr)

merged_data$eduhd2 <- ifelse(
  merged_data$eduhd %in% c("University", "Postgraduate"),
  "University or higher",
  "Below university"
)

merged_data$eduhd2 <- factor(merged_data$eduhd2)

# Define scientific fields
scientific_fields <- c("Informatics & Computer Science")

# Recode certif
merged_data$certif2 <- ifelse(
  merged_data$certif %in% scientific_fields,
  "Scientific",
  "Social sciences"
)

# Convert to factor
merged_data$certif2 <- factor(merged_data$certif2)

summary(merged_data$eduhd2)
summary(merged_data$certif2)
merged_data$emp_status_HH <- ifelse(
  merged_data$employment_status_HH %in% c("Private sector", "Public sector"),
  "Employed",
  ifelse(
    merged_data$employment_status_HH == "Unemployed (actively seeking)",
    "Unemployed (actively seeking)",
    "Unemployed (not actively seeking)"
  )
)

# Convert to factor
merged_data$emp_status_HH <- factor(merged_data$emp_status_HH)

#############only 2 categories emps status###########
merged_data$emp_status_HH2 <- ifelse(
  merged_data$emp_status_HH == "Employed",
  "Employed",
  "Unemployed"
)
merged_data$emp_status_HH2 <- factor(merged_data$emp_status_HH2)
summary(merged_data$emp_status_HH2)
summary(merged_data$sexhd)
#############age#################
merged_data$age_group <- ifelse(merged_data$age <30, "<30", "30+")
merged_data$age_group <- factor(merged_data$age_group)
summary(merged_data$age_group)
library(dplyr)

merged_data <- merged_data %>%
  mutate(income_group = factor(ntile(total_income, 4),
                               labels = c("Lower Class", "Lower-Middle Class", "Upper-Middle Class", "Upper Class")))
################################new univariate descriptives##################

library(ggplot2)
library(dplyr)




########################bar charts 
plot_bar_pct <- function(data, var, title, xlab = "", flip = TRUE) {
  
  df <- data %>%
    filter(!is.na({{var}})) %>%   # ✅ remove missing values here
    count({{var}}) %>%
    mutate(
      pct = n / sum(n),
      label = paste0(round(pct * 100, 1), "%")
    )
  
  df[[deparse(substitute(var))]] <- reorder(
    df[[deparse(substitute(var))]], df$n
  )
  
  p <- ggplot(df, aes(x = {{var}}, y = paste0(round(pct * 100, 1), "%"))) +
    geom_col(fill = "#2C7FB8", width = 0.7) +
    
    geom_text(aes(label = label),
              size = 4,
              hjust = ifelse(flip, -0.1, 0.5),
              vjust = ifelse(flip, 0.5, -0.5)) +
    
    labs(title = title,
         x = xlab,
         y = "Percentage") +
    
    theme_minimal(base_size = 13) +
    theme(
      plot.title = element_text(face = "bold"),
      panel.grid.major.y = element_blank()
    )
  
  if (flip) {
    p <- p + coord_flip()
  }
  
  return(p)
}



print(
  plot_bar_pct(merged_data, certif_group,
               "Distribution of Education Fields",
               "Education Field")
)


plot_bar_pct(merged_data, indhd_group,
             "Economic Activity of Household Head",
             "Type of Activity")


plot_bar_pct(merged_data, sectorhd, "Sector of Household Head Employment")





####################################Piecharts################
plot_pie_pct <- function(data, var, title) {
  
  df <- data %>%
    filter(!is.na({{var}})) %>%   # remove missing
    count({{var}}) %>%
    mutate(
      pct = n / sum(n),
      label = paste0(round(pct * 100, 1), "%")
    )
  
  ggplot(df, aes(x = "", y = n, fill = {{var}})) +
    geom_col(width = 1, color = "white") +
    coord_polar(theta = "y") +
    
    geom_text(aes(label = label),
              position = position_stack(vjust = 0.2),
              size = 2) +
    
    labs(title = title, fill = "") +
    theme_void() +
    theme(
      plot.title = element_text(face = "bold")
    )
}

plot_pie_pct(merged_data,sex,"Gender of Respondents")
plot_pie_pct(merged_data,rururb,"Area of Residence")

plot_pie_pct(round4_data, immigr, "Migration Status")
plot_pie_pct(round4_data, disabl, "Disability Status")
##################################normality test forr unemployment duration####################
nrow(merged_data)

shapiro.test(merged_data$unempdur)

hist(merged_data$unempdur, probability = TRUE)
lines(density(merged_data$unempdur))



qqnorm(merged_data$unempdur)
qqline(merged_data$unempdur, col = "red")



nrow(merged_data)







sum(!is.na(merged_data$unempdur))

summary(merged_data$rururb)
############################ols######################
names(merged_data)
summary(merged_data)

ols_model <- lm(unempdur ~ age + factor(sex) + factor(rururb) + total_income + factor(eduhd)+ factor(sectorhd)+factor(mashd),
                data = merged_data)

plot(ols_model)



summary(ols_model)




################correlation between numeric variables


ggpairs(
  data = merged_data,
  columns = c("total_income", "age")
) + 
  ggtitle("Correlation Matrix")

num_data <- merged_data[, c("total_income","age")]

cor_matrix <- cor(num_data, use = "complete.obs")


summary(num_data)

library(corrplot)

corrplot(cor_matrix,
         method = "color",
         type = "upper",
         order = "hclust",
         tl.cex = 0.8,
         addCoef.col = "black")

library(car)

vif(ols_model)

summary(merged_data$rururb)

################################################
library(vcd)

mosaic(
  ~ rururb + sex ,
  data = merged_data,
  shade = TRUE,
  labeling_args = list(
    gp_labels = grid::gpar(fontsize = 5.5),
    gp_varnames = grid::gpar(fontsize = 5.5)
  )
)
#########################################################

res <- ols_model$residuals
std_res <- rstandard(ols_model)
fit <- ols_model$fitted.values

# Boxplot
n<-boxplot(res, main = "Residuals Boxplot")

# Residual plot
plot(res, main = "Residuals Plot", pch = 16)
abline(h = 0, col = "red")

# Cook's distance
cd <- cooks.distance(ols_model)
plot(cd, pch = 16, col = "blue",
     main = "Cook's Distance")
abline(h = 4/length(res), col = "red")

# Residuals vs fitted
plot(fit, std_res,
     xlab = "Fitted Values",
     ylab = "Standardized Residuals",
     main = "Residuals vs Fitted",
     pch = 16)

abline(h = 0, col = "red")


std_res <- rstandard(ols_model)

##############################################################

##################new changes in variables############################


boxplot(merged_data$unempdur)
summary(merged_data)




##########################################################################3
library(quantreg)
library(performance)
rq_model <- rq(unempdur ~  sex + rururb + income_group
             + eduhd2+ emp_status_HH2 + sexhd,
               tau = 0.5,
               data = merged_data)
summary(rq_model)
model_performance(rq_model)



###########interaction between sex and rururb#################33
rq_model1 <- rq(unempdur ~  sex + rururb + income_group
                + eduhd2+ emp_status_HH2,
                tau = 0.5,
                data = merged_data)
summary(rq_model1)
#####################interaction between sex and certif#################3
rq_model2 <- rq(unempdur ~  sex + rururb + income_group
                + eduhd2+ emp_status_HH2 ,
                tau = 0.5,
                data = merged_data)
summary(rq_model2)
####################interaction between sex and eduhd##############
rq_model3 <- rq(unempdur ~  sex + rururb + income_group
                + eduhd2,
                tau = 0.5,
                data = merged_data)
summary(rq_model3)
###################interaction between##########
rq_model4 <- rq(unempdur ~  sex + rururb + income_group
                + eduhd2+
                  sex :eduhd2 +
                  sex :rururb +
                  rururb : income_group,
                tau = 0.5,
                data = merged_data)
summary(rq_model4)
#####################all in all#######################3
rq_model5 <-  rq(unempdur ~  sex + rururb + income_group
                 + eduhd2+
                   sex :eduhd2 +
                   sex :rururb,
                 tau = 0.5,
                 data = merged_data)
summary(rq_model5)



######################################################
rq_model6 <-  rq(unempdur ~ age_group + sex + rururb + log_income +
                   certif2 + eduhd2 + emp_status_HH + sexhd+
                   sex:rururb +
                   log_income:sex +
                   sexhd:rururb+
                   age_group:sex,
                 tau = 0.5,
                 data = merged_data)
summary(rq_model6)
###########################################
rq_model7 <- rq(unempdur ~ age_group + sex + rururb + log_income +
                    certif2 + eduhd2 + emp_status_HH + sexhd+
                    sex:rururb +
                    log_income:sex +
                    age_group:sex,
                  tau = 0.5,
                  data = merged_data)
summary(rq_model7)
###################################
rq_model8 <- rq(unempdur ~ age_group + sex + rururb + log_income +
                  certif2 + eduhd2 + emp_status_HH + sexhd+
                  sex:rururb +
                  age_group:sex,
                tau = 0.5,
                data = merged_data)
summary(rq_model8)
################################model erformance#####################
model_performance(rq_model)
model_performance(rq_model1)
model_performance(rq_model2)
model_performance(rq_model3)
model_performance(rq_model4)
model_performance(rq_model5)
model_performance(rq_model6)
model_performance(rq_model7)
model_performance(rq_model8)



##############################3to solve non singularity issue of xtx################
# Or use 1000 resamples to get your standard errors
summary(rq_model2, se = "boot", R = 1000)

# Fit a null model at the same tau (e.g., 0.5)
null_model <- rq(unempdur ~ 1, data = merged_data, tau = 0.5)

# Calculate R1
1 - (rq_model2$rho / null_model$rho)


resids2 <- residuals(rq_model2)
plot(resids2, main="Residual Plot", ylab="Residuals")
abline(h = 0, col = "red")

preds2 <- predict(rq_model2, newdata = merged_data)
MAE2 <- mean(abs(merged_data$unempdur - preds2))
print(MAE2)


#################bootstraprq1################
summary(rq_model1, se = "boot", R = 1000)

# Fit a null model at the same tau (e.g., 0.5)
null_model <- rq(unempdur ~ 1, data = merged_data, tau = 0.5)

# Calculate R1
1 - (rq_model1$rho / null_model$rho)


resids1 <- residuals(rq_model1)
plot(resids1, main="Residual Plot", ylab="Residuals")
abline(h = 0, col = "red")

preds1 <- predict(rq_model1, newdata = merged_data)
MAE1 <- mean(abs(merged_data$unempdur - preds1))
print(MAE1)

#######################bootstrap rq##########################

summary(rq_model, se = "boot", R = 1000)

# Calculate R1
1 - (rq_model$rho / null_model$rho)


resids <- residuals(rq_model)
plot(resids, main="Residual Plot", ylab="Residuals")
abline(h = 0, col = "red")

preds <- predict(rq_model, newdata = merged_data)
MAE <- mean(abs(merged_data$unempdur - preds))
print(MAE)

################################bootstrap rq3#############

summary(rq_model3, se = "boot", R = 1000)

# Calculate R1
1 - (rq_model3$rho / null_model$rho)


resids3 <- residuals(rq_model3)
plot(resids3, main="Residual Plot", ylab="Residuals")
abline(h = 0, col = "red")

preds3 <- predict(rq_model3, newdata = merged_data)
MAE3 <- mean(abs(merged_data$unempdur - preds3))
print(MAE3)


#######################bootstrap rq4######################
summary(rq_model4, se = "boot", R = 1000)

# Calculate R1
1 - (rq_model4$rho / null_model$rho)


resids4 <- residuals(rq_model4)
plot(resids4, main="Residual Plot", ylab="Residuals")
abline(h = 0, col = "red")

preds4 <- predict(rq_model4, newdata = merged_data)
MAE4 <- mean(abs(merged_data$unempdur - preds4))
print(MAE4)


######################ootstrap rq5###############################
summary(rq_model5, se = "boot", R = 1000)

# Calculate R1
1 - (rq_model5$rho / null_model$rho)


resids5 <- residuals(rq_model5)
plot(resids5, main="Residual Plot", ylab="Residuals")
abline(h = 0, col = "red")

preds5 <- predict(rq_model5, newdata = merged_data)
MAE5 <- mean(abs(merged_data$unempdur - preds5))
print(MAE5)
########################rq6###################
# Calculate R1
1 - (rq_model6$rho / null_model$rho)


resids6 <- residuals(rq_model6)
plot(resids6, main="Residual Plot", ylab="Residuals")
abline(h = 0, col = "red")

preds6 <- predict(rq_model6, newdata = merged_data)
MAE6 <- mean(abs(merged_data$unempdur - preds6))
print(MAE6)
################################rq7#########33333333
# Calculate R1
1 - (rq_model4$rho / null_model$rho)


resids7 <- residuals(rq_model7)
plot(resids7, main="Residual Plot", ylab="Residuals")
abline(h = 0, col = "red")

preds7 <- predict(rq_model7, newdata = merged_data)
MAE7 <- mean(abs(merged_data$unempdur - preds7))
print(MAE7)












#####################bivariate######################
#############mean by group##################


aggregate(total_income~mashd,data = merged_data, mean)
certif_group<-aggregate(unempdur~certif_group,data = merged_data, mean)

ruruban<-aggregate(unempdur~rururb,data = merged_data, mean)

sex<-aggregate(unempdur~sex,data=merged_data, mean)

income<-aggregate(unempdur~income_cat,data=merged_data, mean)



summary(merged_data)

#############bivariate w certif########

aggregate(unempdur~certif_group,data = merged_data, mean)

##############rururb bivariate##############
aggregate(unempdur~rururb,data = merged_data, mean)

######################bivariate w/ gender###################
aggregate(unempdur~sex,data = merged_data, mean)

##########################bivariate w income cat
aggregate(unempdur~income_cat,data = merged_data, mean)
##########################descriptives of unemployment duration####################


###########################################
library(dplyr)
library(DescTools)
merged_data %>%
  summarise(across(c(unempdur,age,total_income),
                   list(
                     mean = ~mean(.x, na.rm = TRUE),
                     median = ~median(.x, na.rm = TRUE),
                     sd = ~sd(.x, na.rm = TRUE),
                     min = ~min(.x, na.rm = TRUE),
                     max = ~max(.x, na.rm = TRUE),
                     q25 = ~quantile(.x, 0.25, na.rm = TRUE),
                     q75 = ~quantile(.x, 0.75, na.rm = TRUE),
                     skew = ~Skew(.x),
                     kurt = ~Kurt(.x)
                   )))

hist(merged_data$age, probability = TRUE)
lines(density(merged_data$age))
hist(merged_data$total_income, probability = TRUE)
lines(density(merged_data$total_income))
###############################################################
summary(round4_data)
summary(merged_data)
nrow(merged_data)


table(merged_data$emp_status_HH)
table(merged_data$certif2)

library(car)

lm_model <- lm(unempdur ~ sex + rururb + income_group + certif2 + eduhd2 + emp_status_HH2 + sexhd,
               data = merged_data)

vif(lm_model)




table(merged_data$sex, merged_data$income_group)
table(merged_data$certif2, merged_data$sex)
table(merged_data$certif2, merged_data$rururb)
table(merged_data$certif2, merged_data$income_group)
################################################

######################Cluster Analysis##########################
library(dplyr)
set.seed(123)

data_cluster <- merged_data %>%
  select(sex, rururb, income_group, eduhd2, emp_status_HH2) %>%
  mutate(across(where(is.character), as.factor)) %>%
  mutate(across(where(is.factor), as.numeric)) %>%
  na.omit() %>%
  scale()

###################### Robustness Check ##########################

# Distance matrix (Euclidean, consistent with k-means)
dist_matrix <- dist(data_cluster, method = "euclidean")

# Hierarchical clustering using Ward's method
hc_ward <- hclust(dist_matrix, method = "ward.D2")

# Plot dendrogram
plot(hc_ward, labels = FALSE, main = "Hierarchical Clustering - Ward's Method")

# Cut into 3 clusters
hc_clusters_3 <- cutree(hc_ward, k = 3)

# K-means
set.seed(123)
kmeans_result <- kmeans(data_cluster, centers = 3, nstart = 25)

# Cross-tabulation
comparison <- table(KMeans = kmeans_result$cluster,
                    Hierarchical = hc_clusters_3)

comparison

# Choose number of clusters
wss <- numeric(10)

for (k in 1:10) {
  wss[k] <- sum(kmeans(data_cluster, centers = k, nstart = 25)$withinss)
}

plot(1:10, wss, type = "b",
     xlab = "Number of clusters",
     ylab = "WSS")
kmeans_result <- kmeans(data_cluster, centers = 2, nstart = 25)

# Evaluate cluster quality
library(cluster)

sil <- silhouette(kmeans_result$cluster, dist(data_cluster))
plot(sil,
     col = "lightgray",
     border = NA,
     main = "Silhouette Plot",
     xlab = "Silhouette width")

aggregate(sil[,3], by = list(cluster = kmeans_result$cluster), mean)
mean(sil[, 3])  # average silhouette width

# Interpretation
aggregate(data_cluster,
          by = list(cluster = kmeans_result$cluster),
          mean)

merged_data$cluster <- kmeans_result$cluster
aggregate(unempdur ~ cluster, data = merged_data, 
          FUN = function(x) c(mean = mean(x, na.rm=TRUE),
                              median = median(x, na.rm=TRUE)))

# ANOVA Test
shapiro.test(merged_data$unempdur)

kruskal.test(unempdur ~ factor(cluster), data = merged_data)

centroids <- aggregate(data_cluster[, c("sex","rururb","income_group","eduhd2","emp_status_HH2")],
                       by = list(cluster = kmeans_result$cluster),
                       mean)
duration_means <- aggregate(unempdur ~ cluster, data = merged_data, mean)

final_table <- merge(centroids, duration_means, by = "cluster")
final_table

