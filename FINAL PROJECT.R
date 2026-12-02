library(dplyr)
library(tidyr)
library(data.table)

layoffs1 <- read.csv("~/Downloads/archive/ai-layoffs-register.csv")

summary(layoffs1)
layoffs <- data.frame(layoffs1)
layoffs$Roles.counted2 <- ifelse(is.na(layoffs$Roles.counted), layoffs$Roles.reported..not.counted., layoffs$Roles.counted)
layoffs <- layoffs[!is.na(layoffs$Roles.counted2), ]

unique(layoffs$Attribution)  
unique(layoffs$Job.families) 
colnames(layoffs)

layoffs_jobs <- data.frame(layoffs$Job.families)

setDT(layoffs)[, paste0("Jobfamily", 1:5) := tstrsplit(Job.families, ";")]
layoffs

layoffs$Date <- as.Date.numeric(layoffs$Date)
layoffs$Jobfamily1 <- ifelse(layoffs$Jobfamily1 == "Not specified", "NA", )

layoff_function <- glm(Roles.counted2 ~ Attribution + (1|Jobfamily1) + , data = layoffs, family = poisson)
summary(layoff_function)

layoffs$

layoffs <- layoffs %>%
  mutate(Attribution = case_when(
    Attribution == "mixed" ~ 0,
    Attribution == "explicit" ~ 1,
    Attribution == "blamed" ~ 2
  ))

layoffs <- layoffs %>%
  mutate(Execution = case_when(
    Execution == "announced" ~ 0,
    Execution == "partial" ~ 1,
    Execution == "executed" ~ 2
  ))

numeric_cols <- layoffs %>%
  select(Roles.counted2, Attribution, Execution)
numeric_cols <- na.omit(numeric_cols)
pca <- prcomp(numeric_cols, scale = TRUE)
summary(pca)
plot(pca, type = "l", main = "Scree Plot")
biplot(pca, main = "PCA Biplot")
loadings_df <- as.data.frame(pca$rotation)
loadings_df$Variable <- rownames(pca$rotation)
print(loadings_df)

