library("lme4")
library("lcsm")
library("leaps")
library("ISLR")
library("ggplot2")
library("lattice")
library("caret")
library("tidyverse")
library("dplyr")
library("haven")
library("stats")
library("lavaan")
library("interactions")

## Read in wave 1 and 3
Tilda_Wave_1 <- read_sav("/Users/niallcostello/Desktop/PhD/TILDA CR Study/TILDA Public Data/0053_TILDA_All Waves minus Harmonized/0053-01_TILDA_Wave1/0053-01_TILDA_Wave1_Data/SPSS/0053-01_TILDA_Wave1_PMF_v1.12.sav")
Tilda_Wave_3 <- read_sav("/Users/niallcostello/Desktop/PhD/TILDA CR Study/TILDA Public Data/0053_TILDA_All Waves minus Harmonized/0053-04_TILDA_Wave3/0053-04_TILDA_Wave3_Data/SPSS/0053-04_TILDA_Wave3_PMF_v3.6.sav")

## Wave 1 variables clean
COLNUMCTT1T1 <- which(colnames(Tilda_Wave_1) == "COGtrail1time")
print(COLNUMCTT1T1)
COLNUMCTT2T1 <- which(colnames(Tilda_Wave_1) == "COGtrail2time")
print(COLNUMCTT2T1)
COLNUMCTT1T2 <- which(colnames(Tilda_Wave_3) == "COGtrail1time")
print(COLNUMCTT1T2)
COLNUMCTT2T2 <- which(colnames(Tilda_Wave_3) == "COGtrail2time")
print(COLNUMCTT2T2)
COLNUM1Cog1T1 <- which(colnames(Tilda_Wave_1) == "ph117")
print(COLNUM1Cog1T1)
COLNUM1Cog2T1 <- which(colnames(Tilda_Wave_1) == "ph119")
print(COLNUM1Cog2T1)
COLNUM2Cog1T1 <- which(colnames(Tilda_Wave_1) == "ph118")
print(COLNUM2Cog1T1)
COLNUM2Cog2T1 <- which(colnames(Tilda_Wave_1) == "ph120")
print(COLNUM2Cog2T1)
COLNUMDelCog1T1 <- which(colnames(Tilda_Wave_1) == "ph712")
print(COLNUMDelCog1T1)
COLNUMDelCog2T1 <- which(colnames(Tilda_Wave_1) == "ph713")
print(COLNUMDelCog2T1)
COLSARTmean <- which(colnames(Tilda_Wave_1) == "COGsartRawMean")
print(COLSARTmean)
COLSARTsd <- which(colnames(Tilda_Wave_1) == "COGsartRawStdev")
print(COLSARTsd)
COLSARTcoeff <- which(colnames(Tilda_Wave_1) == "COGsartCoeff")
print(COLSARTcoeff)
COLSARTmeancook <- which(colnames(Tilda_Wave_1) == "COGsartCookedMean")
print(COLSARTmeancook)
COLSARTsdcook <- which(colnames(Tilda_Wave_1) == "COGsartCookedStdev")
print(COLSARTsdcook)
COLTugTimeSec <- which(colnames(Tilda_Wave_1) == "FRtugSpeed")
print(COLTugTimeSec)
COLLonliness <- which(colnames(Tilda_Wave_1) == "MHucla_loneliness")
print(COLLonliness)
COLanxiety <- which(colnames(Tilda_Wave_1) == "MHhadsa_scq")
print(COLanxiety)
COLmmse <- which(colnames(Tilda_Wave_1) == "COGmmse_ha")
print(COLmmse)
COLanxiety <- which(colnames(Tilda_Wave_1) == "SCQpss1")
print(COLanxiety)
COLTugTimeSec <- which(colnames(Tilda_Wave_1) == "FRtugTimeSec")
print(COLTugTimeSec)

colnames(Tilda_Wave_1)[1218] <- "CTT1W1"
colnames(Tilda_Wave_1)[1219] <- "CTT2W1"
colnames(Tilda_Wave_3)[938] <- "CTT1W3"
colnames(Tilda_Wave_3)[939] <- "CTT2W3"
colnames(Tilda_Wave_1)[145] <- "Imm1Cog1W1"
colnames(Tilda_Wave_1)[147] <- "Imm1Cog2W1"
colnames(Tilda_Wave_1)[146] <- "Imm2Cog1W1"
colnames(Tilda_Wave_1)[148] <- "Imm2Cog2W1"
colnames(Tilda_Wave_1)[318] <- "DelCog1W1"
colnames(Tilda_Wave_1)[319] <- "DelCog2W1"
colnames(Tilda_Wave_1)[1221] <- "SARTcoeffW1"
colnames(Tilda_Wave_1)[1222] <- "SARTcookmeanW1"
colnames(Tilda_Wave_1)[1223] <- "SARTSDcookW1"
colnames(Tilda_Wave_1)[1226] <- "SARTMeanW1"
colnames(Tilda_Wave_1)[1227] <- "SARTSDW1"
colnames(Tilda_Wave_1)[1268] <- "TUGSpeedW1"
colnames(Tilda_Wave_1)[1465] <- "LonelinessW1"
colnames(Tilda_Wave_1)[1450] <- "AnxietyW1"
colnames(Tilda_Wave_1)[1181] <- "MMSEW1"
colnames(Tilda_Wave_1)[1267] <- "TUGSECW1"


Tilda_Wave_1 <- Tilda_Wave_1 %>% 
  mutate(Imm1Cog1W1 = ifelse(Imm1Cog1W1 %in% c (-99, -98, -1), NA, Imm1Cog1W1)) %>% 
  mutate(Imm1Cog2W1 = ifelse(Imm1Cog2W1 %in% c (-99, -98, -1), NA, Imm1Cog2W1)) %>% 
  mutate(Imm2Cog1W1 = ifelse(Imm2Cog1W1 %in% c (-99, -98, -1), NA, Imm2Cog1W1)) %>% 
  mutate(Imm2Cog2W1 = ifelse(Imm2Cog2W1 %in% c (-99, -98, -1), NA, Imm2Cog2W1)) %>% 
  mutate(DelCog1W1 = ifelse(DelCog1W1 %in% c (-99, -98, -1), NA, DelCog1W1)) %>% 
  mutate(DelCog2W1 = ifelse(DelCog2W1 %in% c (-99, -98, -1), NA, DelCog2W1))


Tilda_Wave_1 <- Tilda_Wave_1 %>% 
  mutate(SCQsocact3 = ifelse(SCQsocact3 %in% c (-878, -867, -856, -812 ), NA, SCQsocact3)) %>% 
  mutate(SCQsocact4 = ifelse(SCQsocact4 %in% c (-878, -867, -812), NA, SCQsocact4)) %>% 
  mutate(SCQsocact5 = ifelse(SCQsocact5 %in% c (-823, -812), NA, SCQsocact5)) %>% 
  mutate(SCQsocact9 = ifelse(SCQsocact9 %in% c (-856, -845, -812), NA, SCQsocact9)) %>% 
  mutate(SCQsocact10 = ifelse(SCQsocact10 %in% c (-856, -845, -812), NA, SCQsocact10)) %>% 
  mutate(SCQsocact11 = ifelse(SCQsocact11 %in% c (-878, -845, -812 ), NA, SCQsocact11)) %>% 
  mutate(SCQsocact12 = ifelse(SCQsocact12 %in% c (-823, -812 ), NA, SCQsocact12)) %>% 
  mutate(SCQsocact13 = ifelse(SCQsocact13 %in% c (-823, -812), NA, SCQsocact13)) %>% 
  mutate(SCQsocact14 = ifelse(SCQsocact14 %in% c (-878, -834, -812), NA, SCQsocact14))

Tilda_Wave_1$SCQsocact3 <- 9 - Tilda_Wave_1$SCQsocact3
Tilda_Wave_1$SCQsocact4 <- 9 - Tilda_Wave_1$SCQsocact4
Tilda_Wave_1$SCQsocact5 <- 9 - Tilda_Wave_1$SCQsocact5
Tilda_Wave_1$SCQsocact9 <- 9 - Tilda_Wave_1$SCQsocact9
Tilda_Wave_1$SCQsocact10 <- 9 - Tilda_Wave_1$SCQsocact10
Tilda_Wave_1$SCQsocact11 <- 9 - Tilda_Wave_1$SCQsocact11
Tilda_Wave_1$SCQsocact12 <- 9 - Tilda_Wave_1$SCQsocact12
Tilda_Wave_1$SCQsocact13 <- 9 - Tilda_Wave_1$SCQsocact13
Tilda_Wave_1$SCQsocact14 <- 9 - Tilda_Wave_1$SCQsocact14

Tilda_Wave_1 <- Tilda_Wave_1 %>% 
  mutate(SESsocial_class = ifelse(SESsocial_class == -1, NA,  SESsocial_class))

table(Tilda_Wave_1$SESsocial_class)

modelEngFacModW1 <- '
  # Define the latent factor F1
  ModEng =~ SCQsocact3 + SCQsocact4 + SCQsocact5 + SCQsocact9 + SCQsocact10 + SCQsocact11 + SCQsocact12 + SCQsocact13 + SCQsocact14

        SCQsocact4 ~~ SCQsocact11
        SCQsocact3 ~~ SCQsocact14
        SCQsocact5 ~~ SCQsocact13
        SCQsocact10 ~~ SCQsocact11
'

fitModW1 <- cfa(modelEngFacModW1, data = Tilda_Wave_1, missing = "FIML")

# Get a summary of the results
summary(fitModW1, fit.measures = TRUE, standardized = TRUE)

factor_scoresW1 <- lavPredict(fitModW1)

Tilda_Wave_1$EngScoresW1 <- factor_scoresW1

## Wave 3 variables clean
COLNUM1Cog1T3 <- which(colnames(Tilda_Wave_3) == "ph117")
print(COLNUM1Cog1T3)
COLNUM1Cog2T3 <- which(colnames(Tilda_Wave_3) == "ph119")
print(COLNUM1Cog2T3)
COLNUM2Cog1T3 <- which(colnames(Tilda_Wave_3) == "ph118")
print(COLNUM2Cog1T3)
COLNUM2Cog2T3 <- which(colnames(Tilda_Wave_3) == "ph120")
print(COLNUM2Cog2T3)
COLNUMDelCog1T3 <- which(colnames(Tilda_Wave_3) == "ph712")
print(COLNUMDelCog1T3)
COLNUMDelCog2T3 <- which(colnames(Tilda_Wave_3) == "ph713")
print(COLNUMDelCog2T3)
COLSARTmean <- which(colnames(Tilda_Wave_3) == "COGsartRawMean")
print(COLSARTmean)
COLSARTsd <- which(colnames(Tilda_Wave_3) == "COGsartRawStdev")
print(COLSARTsd)
COLSARTcoeff <- which(colnames(Tilda_Wave_3) == "COGsartCoeff")
print(COLSARTcoeff)
COLSARTmeancook <- which(colnames(Tilda_Wave_3) == "COGsartCookedMean")
print(COLSARTmeancook)
COLSARTsdcook <- which(colnames(Tilda_Wave_3) == "COGsartCookedStdev")
print(COLSARTsdcook)
COLTugTimeSec <- which(colnames(Tilda_Wave_3) == "FRtugSpeed")
print(COLTugTimeSec)
COLLonliness <- which(colnames(Tilda_Wave_3) == "MHucla_loneliness")
print(COLLonliness)
COLanxiety <- which(colnames(Tilda_Wave_3) == "MHhadsa_capi")
print(COLanxiety)
COLStress <- which(colnames(Tilda_Wave_3) == "PSSscore")
print(COLStress)
COLmmse <- which(colnames(Tilda_Wave_3) == "COGmmse")
print(COLmmse)
COLTugTimeSec <- which(colnames(Tilda_Wave_3) == "FRtugTimeSec")
print(COLTugTimeSec)




colnames(Tilda_Wave_3)[170] <- "Imm1Cog1W3"
colnames(Tilda_Wave_3)[172] <- "Imm1Cog2W3"
colnames(Tilda_Wave_3)[171] <- "Imm2Cog1W3"
colnames(Tilda_Wave_3)[173] <- "Imm2Cog2W3"
colnames(Tilda_Wave_3)[261] <- "DelCog1W3"
colnames(Tilda_Wave_3)[262] <- "DelCog2W3"
colnames(Tilda_Wave_3)[996] <- "SARTcoeffW3"
colnames(Tilda_Wave_3)[994] <- "SARTcookmeanW3"
colnames(Tilda_Wave_3)[995] <- "SARTSDcookW3"
colnames(Tilda_Wave_3)[992] <- "SARTMeanW3"
colnames(Tilda_Wave_3)[993] <- "SARTSDW3"
colnames(Tilda_Wave_3)[1007] <- "TUGSpeedW3"
colnames(Tilda_Wave_3)[27] <- "LonelinessW3"
colnames(Tilda_Wave_3)[20] <- "AnxietyW3"
colnames(Tilda_Wave_3)[31] <- "StressW3"
colnames(Tilda_Wave_3)[17] <- "MMSEW3"
colnames(Tilda_Wave_3)[1006] <- "TUGSECW3"






Tilda_Wave_3 <- Tilda_Wave_3 %>% 
  mutate(Imm1Cog1W3 = ifelse(Imm1Cog1W3 %in% c (-99, -97, -1), NA, Imm1Cog1W3)) %>% 
  mutate(Imm1Cog2W3 = ifelse(Imm1Cog2W3 %in% c (-99, -97, -1), NA, Imm1Cog2W3)) %>% 
  mutate(Imm2Cog1W3 = ifelse(Imm2Cog1W3 %in% c (-99, -97, -1), NA, Imm2Cog1W3)) %>% 
  mutate(Imm2Cog2W3 = ifelse(Imm2Cog2W3 %in% c (-99, -97, -1), NA, Imm2Cog2W3)) %>% 
  mutate(DelCog1W3 = ifelse(DelCog1W3 %in% c (-99, -97, -1), NA, DelCog1W3)) %>% 
  mutate(DelCog2W3 = ifelse(DelCog2W3 %in% c (-99, -97, -1), NA, DelCog2W3))



Tilda_Wave_3 <- Tilda_Wave_3 %>% 
  mutate(SCQSocAct3 = ifelse(SCQSocAct3 %in% c (-878, -867, -823, -99 ), NA, SCQSocAct3)) %>% 
  mutate(SCQSocAct4 = ifelse(SCQSocAct4 %in% c (-878, -812, -99), NA, SCQSocAct4)) %>% 
  mutate(SCQSocAct5 = ifelse(SCQSocAct5 %in% c (-812, -99), NA, SCQSocAct5)) %>% 
  mutate(SCQSocAct9 = ifelse(SCQSocAct9 %in% c (-99), NA, SCQSocAct9)) %>% 
  mutate(SCQSocAct10 = ifelse(SCQSocAct10 %in% c (-878, -99), NA, SCQSocAct10)) %>% 
  mutate(SCQSocAct11 = ifelse(SCQSocAct11 %in% c (-856, -812, -99), NA, SCQSocAct11)) %>% 
  mutate(SCQSocAct12 = ifelse(SCQSocAct12 %in% c (-99), NA, SCQSocAct12)) %>% 
  mutate(SCQSocAct13 = ifelse(SCQSocAct13 %in% c (-812 , -99), NA, SCQSocAct13)) %>% 
  mutate(SCQSocAct14 = ifelse(SCQSocAct14 %in% c (-812 , -99), NA, SCQSocAct14))


Tilda_Wave_3$SCQSocAct3 <- 9 - Tilda_Wave_3$SCQSocAct3
Tilda_Wave_3$SCQSocAct4 <- 9 - Tilda_Wave_3$SCQSocAct4
Tilda_Wave_3$SCQSocAct5 <- 9 - Tilda_Wave_3$SCQSocAct5
Tilda_Wave_3$SCQSocAct9 <- 9 - Tilda_Wave_3$SCQSocAct9
Tilda_Wave_3$SCQSocAct10 <- 9 - Tilda_Wave_3$SCQSocAct10
Tilda_Wave_3$SCQSocAct11 <- 9 - Tilda_Wave_3$SCQSocAct11
Tilda_Wave_3$SCQSocAct12 <- 9 - Tilda_Wave_3$SCQSocAct12
Tilda_Wave_3$SCQSocAct13 <- 9 - Tilda_Wave_3$SCQSocAct13
Tilda_Wave_3$SCQSocAct14 <- 9 - Tilda_Wave_3$SCQSocAct14

##MMSE Binary
Tilda_Wave_3 <- Tilda_Wave_3  %>% 
  mutate(MMSEBiW3 = ifelse(MMSEW3 > 24, 0, 1))

table(Tilda_Wave_3$MMSEBiW3)

## find ColNum of QoL

ColNumW1 <- which(colnames(Tilda_Wave_1) == "MHcasp19_total")
print(ColNumW1)
colnames(Tilda_Wave_1)[1455] <- "QoLW1"
ColNumW3 <- which(colnames(Tilda_Wave_3) == "MHcasp12_total")
print(ColNumW3)
colnames(Tilda_Wave_3)[25] <- "QoLW3"

## covariates

ed1 <- which(colnames(Tilda_Wave_1) == "dm001")
print(ed1)
colnames(Tilda_Wave_1)[33] <- "edu3"

SES <- which(colnames(Tilda_Wave_1) == "SESsocial_class")
print(SES)
colnames(Tilda_Wave_1)[1480] <- "SES"

SEG <- which(colnames(Tilda_Wave_1) == "SEScurrentSEG")
print(SEG)
colnames(Tilda_Wave_1)[1476] <- "SEG"

EduW3 <- which(colnames(Tilda_Wave_3) == "edu3")
print(EduW3)
colnames(Tilda_Wave_3)[13] <- "edu3W3"

age<- which(colnames(Tilda_Wave_3) == "age")
print(age)
colnames(Tilda_Wave_3)[11] <- "ageW3"
attributes(Tilda_Wave_3$ageW3)
MH <- which(colnames(Tilda_Wave_1) == "MHcesd_capi")
print(MH)
attributes(Tilda_Wave_1$MHcesd_capi)
colnames(Tilda_Wave_1)[1448] <- "CESDW1"
MHSDepW3 <- which(colnames(Tilda_Wave_3) =="MHcesd_ha")
print(MHSDepW3)
colnames(Tilda_Wave_3)[937] <- "CESDW3"

## reverse score SES 
Tilda_Wave_1$SESR <- 9 - Tilda_Wave_1$SES
table(Tilda_Wave_1$SES)
table

## Merge files

TildaW1 <- Tilda_Wave_1 %>% 
  select("id","edu3", "age", "sex", "CESDW1","AnxietyW1", "CTT1W1", "CTT2W1","SARTMeanW1","SARTSDW1","SARTcoeffW1", "SARTcookmeanW1", "SARTSDcookW1", "SES", "SESR","Imm1Cog1W1",
         "Imm1Cog2W1", "Imm2Cog1W1", "Imm2Cog2W1", "DelCog1W1", "DelCog2W1", "TUGSpeedW1", "EngScoresW1", "LonelinessW1","QoLW1", "TUGSECW1", "MMSEW1")

TildaW3 <- Tilda_Wave_3 %>% 
  select("id","ageW3", "edu3W3", "QoLW3", "CTT1W3", "CTT2W3", "SARTMeanW3","SARTSDW3","SARTcoeffW3", "SARTcookmeanW3", "SARTSDcookW3","Imm1Cog1W3","Imm1Cog2W3", "Imm2Cog1W3", "Imm2Cog2W3", "DelCog1W3", 
         "TUGSpeedW3", "AnxietyW3","LonelinessW3", "CESDW3", "MMSEBiW3", "TUGSECW3","SCQSocAct3", "SCQSocAct4", "SCQSocAct5", "SCQSocAct9", "SCQSocAct10", "SCQSocAct11", "SCQSocAct12", 
         "SCQSocAct13", "SCQSocAct14", "MMSEW3")

## merge full data frames

MergeFull <- merge(TildaW1, TildaW3, by = c("id"))




## calculate z scores from baseline 

# Step 1: Compute mean and standard deviation for Wave 1 measures
w1_means <- MergeFull %>%
  summarise(
    CTT1W1_mean = mean(CTT1W1, na.rm = TRUE),
    CTT2W1_mean = mean(CTT2W1, na.rm = TRUE),
    SARTMeanW1_mean = mean(SARTMeanW1, na.rm = TRUE), 
    MMSEW1_mean = mean(MMSEW1, na.rm = TRUE)
  )

w1_sds <- MergeFull %>%
  summarise(
    CTT1W1_sd = sd(CTT1W1, na.rm = TRUE),
    CTT2W1_sd = sd(CTT2W1, na.rm = TRUE),
    SARTMeanW1_sd = sd(SARTMeanW1, na.rm = TRUE),
    MMSEW1_sd = mean(MMSEW1, na.rm = TRUE)
  )



# Step 2: Calculate z-scores for Wave 1 and Wave 3 using Wave 1 mean and SD
MergeFull <- MergeFull %>%
  mutate(
    # Z-scores for Wave 1
    CTT1W1_z = (CTT1W1 - w1_means$CTT1W1_mean) / w1_sds$CTT1W1_sd,
    CTT2W1_z = (CTT2W1 - w1_means$CTT2W1_mean) / w1_sds$CTT2W1_sd,
    SARTMeanW1_z = (SARTMeanW1 - w1_means$SARTMeanW1_mean) / w1_sds$SARTMeanW1_sd,
    MMSEW1_z = (MMSEW1 - w1_means$MMSEW1_mean) / w1_sds$MMSEW1_sd,
    
    # Z-scores for Wave 3 (using Wave 1 mean and SD)
    CTT1W3_z = (CTT1W3 - w1_means$CTT1W1_mean) / w1_sds$CTT1W1_sd,
    CTT2W3_z = (CTT2W3 - w1_means$CTT2W1_mean) / w1_sds$CTT2W1_sd,
    SARTMeanW3_z = (SARTMeanW3 - w1_means$SARTMeanW1_mean) / w1_sds$SARTMeanW1_sd,
    MMSEW3_z = (MMSEW3 - w1_means$MMSEW1_mean) / w1_sds$MMSEW1_sd
  )

MergeFull <- MergeFull %>%
  # Create age^2 variable
  mutate(
    Age_sq = age^2
  ) %>%
  # Standardize Age and Age_sq to reduce multicollinearity
  mutate(
    Age_std = (age - mean(age, na.rm = TRUE)) / sd(age, na.rm = TRUE),
    Age_sq_std = (Age_sq - mean(Age_sq, na.rm = TRUE)) / sd(Age_sq, na.rm = TRUE)
  )

## Over 65 DF]

OldDF <- subset(MergeFull, age > 65)
OldDF_clean <- OldDF[!is.na(OldDF$CTT1W1) | !is.na(OldDF$CTT2W1) | !is.na(OldDF$SARTMeanW1), ]


# Base LCSM 
Amodel <- '
  # Latent variables for Wave 1 and Wave 2
  CPS_w1 =~ CTT1W1_z + CTT2W1_z + SARTMeanW1_z
  CPS_w3 =~ CTT1W3_z + CTT2W3_z + SARTMeanW3_z

  # Latent change score
  CPS_change =~ 1*CPS_w3

  # Regression of Wave 2 on Wave 1
  CPS_w3 ~ 1*CPS_w1

  # Regression of CPS_change on CPS_w1
  CPS_change ~ CPS_w1
  #CPS_w1 ~ age + sex + edu3W3 + SESR
  #CPS_w3 ~ age + sex + edu3W3 + SESR


  # Estimate CPS_change mean
  #CPS_change ~ 1

  ## Covariance between residuals of SARTMeanW1 and SARTMeanW3
  SARTMeanW1_z ~~ SARTMeanW3_z
'

## Standardise and fit
#OldDF_standardized <- OldDF
#vars_to_standardize <- c("CTT1W1", "CTT2W1", "SARTMeanW1", "CTT1W3", "CTT2W3", "SARTMeanW3")
#OldDF_standardized[vars_to_standardize] <- scale(OldDF[vars_to_standardize])
fit1 <- lavaan::sem(Amodel, data = OldDF, missing = 'FIML')

# View the summary
summary(fit1, fit.measures = TRUE, standardized = TRUE)

# Base LCSM 
Bmodel <- '
  # Latent variables for Wave 1 and Wave 2
  CPS_w1 =~ CTT1W1_z + lambda2*CTT2W1_z + lambda3*SARTMeanW1_z
  CPS_w3 =~ CTT1W3_z + lambda2*CTT2W3_z + lambda3*SARTMeanW3_z

  # Latent change score
  CPS_change =~ 1*CPS_w3

  # Regression of Wave 2 on Wave 1
  CPS_w3 ~ 1*CPS_w1

  # Regression of CPS_change on CPS_w1
  CPS_change ~ CPS_w1
  #CPS_w1 ~ age + sex + edu3W3 + SESR
  #CPS_w3 ~ age + sex + edu3W3 + SESR


  # Estimate CPS_change mean
  #CPS_change ~ 1

  ## Covariance between residuals of SARTMeanW1 and SARTMeanW3
  SARTMeanW1_z ~~ SARTMeanW3_z
'

## Standardise and fit
#OldDF_standardized <- OldDF
#vars_to_standardize <- c("CTT1W1", "CTT2W1", "SARTMeanW1", "CTT1W3", "CTT2W3", "SARTMeanW3")
#OldDF_standardized[vars_to_standardize] <- scale(OldDF[vars_to_standardize])
fit2 <- lavaan::sem(Bmodel, data = OldDF, missing = 'FIML')

# View the summary
summary(fit2, fit.measures = TRUE, standardized = TRUE)

## Check measurement inariance
lavTestLRT(fit1, fit2)

# Base LCSM 
Cmodel <- '
  # Latent variables for Wave 1 and Wave 2
  CPS_w1 =~ CTT1W1_z + lambda2*CTT2W1_z + lambda3*SARTMeanW1_z
  CPS_w3 =~ CTT1W3_z + lambda2*CTT2W3_z + lambda3*SARTMeanW3_z

  # Latent change score
  CPS_change =~ 1*CPS_w3

  # Regression of Wave 2 on Wave 1
  CPS_w3 ~ 1*CPS_w1

  # Regression of CPS_change on CPS_w1
  CPS_change ~ CPS_w1
  MMSEW3_z ~ CPS_change + Age_std +  Age_sq_std + sex + edu3W3 + SESR + CPS_w1 + MMSEW1_z
  CPS_w1 ~   Age_sq_std + sex + edu3W3 + SESR
  CPS_w3 ~   Age_sq_std + sex + edu3W3 + SESR


  # Estimate CPS_change mean
  #CPS_change ~ 1

  ## Covariance between residuals of SARTMeanW1 and SARTMeanW3
  SARTMeanW1_z ~~ SARTMeanW3_z
  #age ~~ SESR
  #age ~~ edu3W3
  #SESR ~~ edu3W3
  #SESR ~~ sex
  #edu3W3 ~~ sex
  #CTT1W1_z ~~ CTT1W3_z
  #CTT2W1_z ~~ CTT2W3_z
'

## Standardise and fit
#OldDF_standardized <- OldDF
#vars_to_standardize <- c("CTT1W1", "CTT2W1", "SARTMeanW1", "CTT1W3", "CTT2W3", "SARTMeanW3")
#OldDF_standardized[vars_to_standardize] <- scale(OldDF[vars_to_standardize])
fit3 <- lavaan::sem(Cmodel, data = OldDF, missing = 'FIML')

# View the summary
summary(fit3, fit.measures = TRUE, standardized = TRUE)

