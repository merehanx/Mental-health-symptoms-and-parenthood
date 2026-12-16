# -------------------------------------------------------------------------------
# Mental health problems and early parenthood
# Script 5 = Univariate ACE models for continuous age-at-first-birth
# Data file: Datasets/Earlyparenthood-LGCMscores.csv, missing values are 'NA', Data is wide (scores ending with 1= twin1, 2=twin2)
# Phenotype: emotional intercept x3 reporters, emotional slope x3 reporters, externalizing intercept x3 reporters, externalizing slope x3 reporters
# Modified by Meredith Han
# ----------------------------------------------------------------------------------------------------------------------
# Overview:
# Age-at-first-birth in Harden 2014 paper estimated in:
# Univariate twin analysis: A: 0% to 30%, C: 9% to 20%, E: 26% to 92%

# Install packages 
library(OpenMx)
library(psych)
library(foreign)
library(Hmisc)
library(dplyr)
library(ggplot2)
library(openxlsx)#write.xlsx 


setwd("/Users/meredith/Desktop/Early parenthood project/3. Data analysis")
outFileStem <- '/Users/meredith/Desktop/Early parenthood project/4. Results/Aim3-ACE twin models/Univariate/'

# Read in datafile 
data<- read.csv("Datasets/Earlyparenthood-LGCMscoresv4_240826.csv") # with value labels

# Z-standardize the variables 
vars = c("Extinterceptparent", "Extinterceptself", "Extinterceptteacher", "Extslopeparent", "Extslopeself", "Extslopeteacher","Emointerceptparent", "Emointerceptself", "Emointerceptteacher", 
             "Emoslopeparent", "Emoslopeself", "Emoslopeteacher", "ageatfirstbirth")
  
# Not z-standardised
data[vars] <- scale(data[vars])

#hist(data$ageatfirstbirth)



# For this analysis we will only be using Havechildbywave26 labelled as 0 and 1 (ignore those -90, -99)
data$Havechildbywave21[data$Havechildbywave21== -90 | data$Havechildbywave21 == -99] <- NA
data$Havechildbywave26[data$Havechildbywave26 == -90 | data$Havechildbywave26 == -99] <- NA


# Data is currently DOUBLE ENTERED, so each family is included twice, twin 1 and twin 2's data are reversed each time
# This means the data are BOTH long and wide. This is for easy use-ability but is something to bear in mind when it comes to running analyses
# Need wide dataset to run twin analysis, convert the age-at-first-birth to wide with reversed data each time 
# Reshape to wide format using pivot_wider()

# List of columns to reverse within each zygosity group
### double enter all generated variables 

newnames = c("Extinterceptparent", "Extinterceptself", "Extinterceptteacher", "Extslopeparent", "Extslopeself", "Extslopeteacher","Emointerceptparent", "Emointerceptself", "Emointerceptteacher",
             "Emoslopeparent", "Emoslopeself", "Emoslopeteacher", "ageatfirstbirth", "Havechildbywave26")

# Define the column names you want to work with
newnames = c("Extinterceptparent", "Extinterceptself", "Extinterceptteacher", 
             "Extslopeparent", "Extslopeself", "Extslopeteacher",
             "Emointerceptparent", "Emointerceptself", "Emointerceptteacher", 
             "Emoslopeparent", "Emoslopeself", "Emoslopeteacher", 
              "ageatfirstbirth", "Havechildbywave26")  # Assuming 'Havechildbywave26' is the original variable


# Use the newnames to create data2 with reversed values for twins
cols = newnames
data2 <- data %>%
  group_by(randomfamid) %>%
  mutate_at(vars(cols), function(x){
    if (n() == 2){  #Reverse values for twin pairs
      rev(x)
    } else { #Or else, use NA if not a twin pair 
      NA
    }
  }) %>%
  ungroup() %>%
  dplyr::select(newnames) %>%
  rename_all(funs(paste0(., "2"))) %>%
  cbind(data, .)

#change names for twin 1 (1) vs twin 2 (2)
oldnames = c("Extinterceptparent", "Extinterceptself", "Extinterceptteacher", "Extslopeparent", "Extslopeself", "Extslopeteacher","Emointerceptparent", "Emointerceptself", "Emointerceptteacher", 
             "Emoslopeparent", "Emoslopeself", "Emoslopeteacher", "ageatfirstbirth", "Havechildbywave26")

newnames = c("Extinterceptparent1", "Extinterceptself1", "Extinterceptteacher1", "Extslopeparent1", "Extslopeself1", "Extslopeteacher1","Emointerceptparent1", "Emointerceptself1", "Emointerceptteacher1", 
             "Emoslopeparent1", "Emoslopeself1", "Emoslopeteacher1", "ageatfirstbirth1", "Havechildbywave261")

data2 <- data2 %>% rename_at(vars(oldnames), ~ newnames)

# View new column
describe(data2$Emointerceptparent1)
describe(data2$Emointerceptparent2)
describe(data2$ageatfirstbirth1)
describe(data2$ageatfirstbirth2)
describe(data$Havechildbywave26)
describe(data2$Emointerceptteacher_emoslopeteacher1)
describe(data2$Havechildbywave262)
sum(is.na(data2$Havechildbywave262))

# Why is there a sample difference in ageatfirstbirth1 (N=1315) and ageatfirstbirth2 (N=1311)------
# Check for Families with Missing Data in ageatfirstbirth and missing randomfamid

#Identify rows with missing values 
missing_Havechildbywave262 <- data2 %>%
  filter(is.na(Havechildbywave262)) %>%
  dplyr::select(randomfamid, Havechildbywave261, Havechildbywave262)

# Filter the dataset to keep randomfamid values that appear only once (not part of a pair)
result <- data %>%
  group_by(randomfamid) %>%         # Group by randomfamid
  filter(n() == 1) %>%              # Keep only those randomfamid that appear once
  ungroup() %>%                     # Ungroup the data after filtering
  dplyr::select(randomfamid, Havechildbywave26)  # Select the relevant columns

# View the resulting dataset
print(result) #4 families only have 1 twin- we should maybe drop them 

#Regress out covariate sex first 
#!!!We do not need to regress out sex as we have already done so to each individual variable in the LGCM



# 13 continuous
Cont_Vars <- c("Extinterceptparent", "Extinterceptself", "Extinterceptteacher", "Extslopeparent", "Extslopeself", "Extslopeteacher","Emointerceptparent", "Emointerceptself", "Emointerceptteacher", 
             "Emoslopeparent", "Emoslopeself", "Emoslopeteacher", 
             "Extinterceptparent_slopeparent", "Extinterceptself_slopeself", "Extinterceptteacher_slopeteacher", 
             "Emointerceptparent_slopeparent", "Emointerceptself_slopeself", "Emointerceptteacher_emoslopeteacher",
             "ageatfirstbirth")



# Initialize an empty data frame to store the results

uni_cont <- data.frame(Variable = character(), 
                           nMZ_pairs = numeric(), nDZ_pairs = numeric(), 
                           rMZ = numeric(), rDZ = numeric(), 
                           h2=numeric(), h2.CI.lower=numeric(), h2.CI.upper=numeric(),
                           c2=numeric(), c2.CI.lower=numeric(), c2.CI.upper=numeric(),
                           e2=numeric(), e2.CI.lower=numeric(), e2.CI.upper=numeric(), 
                           stringsAsFactors = FALSE)


#Do the same for modelfits
modelfits <- data.frame(
  Variable = character(0),
  Model = character(0),
  AIC = numeric(0),
  Minus2LL = numeric(0),
  DF = numeric(0),
  DiffLL = numeric(0),
  P_value = numeric(0)
)


# Univariate twin analysis for continuous variables ####
### ---------------------------------------------------------------------------
### Start loop (repeat for each variable in Cont_Vars)

for (currentVar in Cont_Vars) {
  # currentVar<-Cont_Vars<-"u1cdegr1"
  ## report progress
  cat("\n", paste("--- Starting run for", currentVar, "- variable", which(Cont_Vars==currentVar), "of", length(Cont_Vars)), "---\n")
  
  ## select variables and data
  nv			<- 1  # number of variables for a twin (i.e., 1 for a univariate model)
  ntv			<- nv*2  # number of variables for a twin pair (2 * nv)
  
  selVars		<- paste(currentVar, c(1,2), sep="")
  
  mzData		<- subset( data2, zygos == 1, selVars )
  dzData		<- subset( data2, zygos == 2, selVars )
  
  mzData <- na.omit(mzData)
  dzData <- na.omit(dzData)
  
  
  
  ## -----------------------------------------------------------------------
  ## Print descriptive statistics by zygosity group
  #
  #describe(mzData)
  #colMeans(mzData,na.rm=TRUE)
  #cov(mzData,use="complete")
  #cor(mzData,use="complete") 
  #describe(dzData)
  #colMeans(dzData,na.rm=TRUE)
  #cov(dzData,use="complete")
  #cor(dzData,use="complete") 
  
  ## -----------------------------------------------------------------------
  ## Graph descriptive statistics by zygosity group
  #
  #par(mfcol=c(1,2))
  #hist(data2[,selVars[1]][data2$zygos==1]) #MZ twins
  #hist(data2[,selVars[2]][data2$zygos==1]) #co-twins of MZ twins
  #hist(data2[,selVars[1]][data2$zygos==2]) #DZ twins
  #hist(data2[,selVars[2]][data2$zygos==2]) #co-twins of DZ twins
  #plot(data2[,selVars[1]][data2$zygos==1],data2[,selVars[2]][data2$zygos==1]) #All MZ twins
  #plot(data2[,selVars[1]][data2$zygos==2],data2[,selVars[2]][data2$zygos==2]) #All DZ twins
  
  
  ## -----------------------------------------------------------------------
  ## Create starting values
  
  ## means
  mzMeanStart	<- mean(mzData[, selVars[1]], na.rm=T)
  dzMeanStart	<- mean(dzData[, selVars[1]], na.rm=T)
  
  ## covariances
  mzCovStart	<- cov(mzData[, selVars], use="complete")[1,2]
  dzCovStart	<- cov(dzData[, selVars], use="complete")[1,2]
  
  ## variance components (for the ACE model)
  
  # (MZ/DZ correlations)
  rMZ			<- cor(mzData,use="complete")
  rDZ			<- cor(dzData,use="complete")
  
  # (Falconer's formulae)
  fA			<- 2*(rMZ[2,1] - rDZ[2,1])
  fC			<- rMZ[2,1] - fA
  fE			<- 1 - rMZ[2,1]
  
  # (ensure no impossible/problematic values)
  if (fA < 0) { fA = 0 } else if (fA >= 0.95) { fA = 0.9 }
  if (fC < 0) { fC = 0 } else if (fC >= 0.95) { fC = 0.9 }
  if (fE < 0) { fE = 0 } else if (fE >= 0.95) { fE = 0.9 }
  
  # (Variance component path values: sqrt(component value * variance). For the
  # ACE model there are assumed to be no variance differences between twin 1
  # and twin 2, so use either)
  V			<- var(data2[, selVars[1]], na.rm=T)
  
  aStart		<- sqrt(fA * V)
  cStart		<- sqrt(fC * V)
  eStart		<- sqrt(fE * V)
  
  ## offset values (so the model doesn't converge too quickly)
  mzMeanStart = mzMeanStart + (mzMeanStart / 10)
  dzMeanStart = dzMeanStart + (dzMeanStart / 10)
  mzCovStart = mzCovStart + (mzCovStart / 10)
  dzCovStart = dzCovStart + (dzCovStart / 10)
  aStart = aStart + 0.05
  cStart = cStart + 0.05
  eStart = eStart + 0.05
  
  
  ## -----------------------------------------------------------------------
  ## 1. Specify and run a fully saturated model (Cholesky decomposition)
  
  ## matrix and algebra for expected means and covariances
  CholMZ		<-mxMatrix( type="Lower", nrow=ntv, ncol=ntv, free=T, values=mzCovStart, name="lowMZ" )
  CholDZ		<-mxMatrix( type="Lower", nrow=ntv, ncol=ntv, free=T, values=dzCovStart, name="lowDZ" )
  MZCov		<-mxAlgebra( expression=lowMZ %*% t(lowMZ), name="expCovMZ" )
  DZCov		<-mxAlgebra( expression=lowDZ %*% t(lowDZ), name="expCovDZ" )
  
  MZMeans		<-mxMatrix( type="Full", nrow=1, ncol=ntv, free=T, values=mzMeanStart, labels=c("Mmz1","Mmz2"), name="expMeanMZ" )
  DZMeans		<-mxMatrix( type="Full", nrow=1, ncol=ntv, free=T, values=dzMeanStart, labels=c("Mdz1","Mdz2"), name="expMeanDZ" )
  
  ## algebras needed for standardizing the covariances
  matI		<-mxMatrix( type="Iden", nrow=ntv, ncol=ntv, name="I")
  MZcor		<-mxAlgebra( expression= solve(sqrt(I*expCovMZ)) %*% expCovMZ %*% solve(sqrt(I*expCovMZ)), name="rMZ" )
  DZcor		<-mxAlgebra( expression= solve(sqrt(I*expCovDZ)) %*% expCovDZ %*% solve(sqrt(I*expCovDZ)), name="rDZ" )
  
  ## data objects for multiple groups
  dataMZ		<- mxData( observed=mzData, type="raw" )
  dataDZ		<- mxData( observed=dzData, type="raw" )
  
  ## objective objects for multiple groups
  ## mxExpectationNormal: objective functions which uses Full Information Maximum
  ## Likelihood, the preferred method for raw data.
  ## Objective functions are functions for which free parameter values are chosen
  ## such that the value of the objective function is minimized.
  objMZ		<- mxExpectationNormal( covariance="expCovMZ", means="expMeanMZ", dimnames=selVars)
  objDZ		<- mxExpectationNormal( covariance="expCovDZ", means="expMeanDZ", dimnames=selVars)
  
  fitFunction	<- mxFitFunctionML()
  
  ## combine groups
  modelMZ		<- mxModel( CholMZ, MZCov, MZMeans, matI, MZcor, dataMZ, objMZ, fitFunction, name="MZ")
  modelDZ		<- mxModel( CholDZ, DZCov, DZMeans, matI, DZcor, dataDZ, objDZ, fitFunction, name="DZ")
  minus2ll	<- mxAlgebra( expression=MZ.objective + DZ.objective, name="m2LL" )
  obj			<- mxFitFunctionAlgebra( "m2LL" )
  Conf		<- mxCI (c ('MZ.rMZ[2,1]', 'DZ.rDZ[2,1]') )
  SatModel	<- mxModel( "Sat", modelMZ, modelDZ, minus2ll, obj, Conf)
  
  ## run saturated model
  SatFit		<- mxRun(SatModel, intervals=T)
  (SatSumm	<- summary(SatFit))
  
  ## generate saturated output
  #SatFit$MZ$expCovMZ
  #SatFit$DZ$expCovDZ
  #SatFit$MZ$rMZ
  #SatFit$DZ$rDZ
  #
  #mxEval(MZ.expMeanMZ, SatFit)
  #mxEval(MZ.expCovMZ, SatFit)
  #mxEval(DZ.expMeanDZ, SatFit)
  #mxEval(DZ.expCovDZ, SatFit)
  
  
  ## -----------------------------------------------------------------------
  ## 2. Specify and run full ACE Model
  
  ## matrix and algebra for expected means vector
  meanG		<- mxMatrix( type="Full", nrow=1, ncol=ntv, free=T, values=mzMeanStart, label="M", name="expMean" )
  
  ## matrices to store a, c, and e path coefficients
  pathA		<-mxMatrix( type="Lower", nrow=nv, ncol=nv, free=T, values=aStart, label="a11", name="a" )
  pathC		<-mxMatrix( type="Lower", nrow=nv, ncol=nv, free=T, values=cStart, label="c11", name="c" )
  pathE		<-mxMatrix( type="Lower", nrow=nv, ncol=nv, free=T, values=eStart, label="e11", name="e" )
  
  ## algebra to generate matrices to hold A, C, and E computed variance components
  covA		<-mxAlgebra( expression=a %*% t(a), name="A" )
  covC		<-mxAlgebra( expression=c %*% t(c), name="C" )
  covE		<-mxAlgebra( expression=e %*% t(e), name="E" )
  
  ## algebra to compute total variance
  covP		<-mxAlgebra( expression=A+C+E, name="V" )
  
  ## algebra to get '1/sd'
  Id			<-mxMatrix( type="Iden", nrow=nv, ncol=nv, name="I")
  SD			<-mxAlgebra( expression=solve(sqrt(I*V)), name="iSD")
  
  ## algebra to compute standardized path estimates
  stA			<-mxAlgebra( expression=a%*%iSD, name="sta")
  stC			<-mxAlgebra( expression=c%*%iSD, name="stc")
  stE			<-mxAlgebra( expression=e%*%iSD, name="ste")
  
  ## algebra to compute standardized variance components
  h2			<-mxAlgebra( expression=A/V, name="h2")
  c2			<-mxAlgebra( expression=C/V, name="c2")
  e2			<-mxAlgebra( expression=E/V, name="e2")
  
  ## algebra to generate a matrix to hold (standardized) estimates
  rowVars		<-Cont_Vars
  colVars		<-rep(c('A','C','E','h2','c2','e2'),each=nv)
  estVars		<-mxAlgebra( expression=cbind(A,C,E,A/V,C/V,E/V), name="Est", dimnames=list(rowVars,colVars))
  
  ## algebra for expected variance/covariance matrices in MZ & DZ twins
  covMZ		<-mxAlgebra( expression= rbind( cbind(A+C+E,A+C), cbind(A+C,A+C+E)  ), 		name="expCovMZ" )
  covDZ		<-mxAlgebra( expression= rbind( cbind(A+C+E,0.5%x%A+C),cbind(0.5%x%A+C,A+C+E)),	name="expCovDZ" )
  
  ## data objects for multiple groups
  dataMZ		<-mxData( observed=mzData, type="raw" )
  dataDZ		<-mxData( observed=dzData, type="raw" )
  
  ## objective objects for multiple groups
  objMZ		<- mxExpectationNormal( covariance="expCovMZ", means="expMean", dimnames=selVars)
  objDZ		<- mxExpectationNormal( covariance="expCovDZ", means="expMean", dimnames=selVars)
  
  fitFunction	<- mxFitFunctionML()
  
  ## combine groups
  params		<-	list(meanG, pathA, pathC, pathE, covA, covC, covE, covP, Id, SD, stA, stC, stE, h2, c2, e2, estVars, fitFunction )
  modelMZ		<-mxModel( params, covMZ, dataMZ, objMZ, name="MZ" )
  modelDZ		<-mxModel( params, covDZ, dataDZ, objDZ, name="DZ" )
  minus2ll	<-mxAlgebra( expression=MZ.objective + DZ.objective, name="m2LL" )
  obj			<-mxFitFunctionAlgebra( "m2LL" )
  Conf		<-mxCI (c ('MZ.h2[1,1]', 'MZ.c2[1,1]', 'MZ.e2[1,1]') )
  ACEModel   	<-mxModel( "ACE", params, modelMZ, modelDZ, minus2ll, obj, Conf) 
  
  ## run full ACE model
  ACEFit		<-mxRun(ACEModel, intervals=T)
  (ACESum		<-summary(ACEFit))
  
  ## generate ACE output
  ACEFit$ACE.h2
  ACEFit$ACE.c2
  ACEFit$ACE.e2
  ACE_Estimate<-round(ACEFit@output$estimate,4)
  ACE_Path<-round(ACEFit$Est@result,4)
  
  
  ## -----------------------------------------------------------------------
  ## 3. Specify and run sub-model: AE
  
  AEModel		<-mxModel( ACEFit, name="AE")
  AEModel		<-omxSetParameters( AEModel, labels="c11", free=F, values=0 )
  AEFit		<-mxRun(AEModel, intervals=T)
  (AESum		<-summary (AEFit))

  AE_Estimate<-round(AEFit@output$estimate)
  AE_Path<-round(AEFit$Est@result)

  
  ## -----------------------------------------------------------------------
  # 4. Specify and run sub-model: CE
  
  CEModel		<-mxModel( ACEFit, name="CE")
  CEModel		<-omxSetParameters( CEModel, labels="a11", free=F, values=0 )
  CEFit		<-mxRun(CEModel, intervals=F)
  (CESum		<-summary (CEFit))
  
  CE_Estimate<-round(CEFit@output$estimate,4)
  CE_Path<-round(CEFit$Est@result,4)
  
  
  ## -----------------------------------------------------------------------
  # 5. Specify and run sub-model: E
  
  EModel		<- mxModel( ACEFit, name="E")
  EModel		<- omxSetParameters( EModel, labels=c("a11","c11"), free=F, values=0 )
  EFit		<- mxRun(EModel)
  (ESum		<- summary(EFit))
  
  E_Estimate<-round(EFit@output$estimate,4)
  E_Path<-round(EFit$Est@result,4)
  
  
  ## -----------------------------------------------------------------------

  ## Compare models: fit statistics
  ## Note: the [2,1] within the compare command  will suppress the fit of the first model
  ## (ACE) to be printed for that comparison (to avoid repeats in the output table)
  # Compare models: fit statistics
  Nested.fit <- rbind(
    mxCompare(SatFit, ACEFit)[2,],  # Comparison between Sat and ACE 
    mxCompare(ACEFit, AEFit)[2,],  # Comparison between ACE and AE
    mxCompare(ACEFit, CEFit)[2,],  # Comparison between ACE and CE
    mxCompare(AEFit, EFit)[2,]     # Comparison between AE and E
  )
  
  SatACE <- mxCompare(SatFit, ACEFit)
  
  #Name the model comparisons 
  ACEAEfit <-  mxCompare(ACEFit, AEFit)
  AE_Efit  <-  mxCompare(AEFit, EFit)
  
  # Perform model comparison
  p_value_ACE_AE <- mxCompare(ACEFit, AEFit)[2, "p" ]
  
  #str(p_value_ACE_AE)
  #view(mxCompare(ACEFit, EFit))
  
  # Conditional extraction based on p-value
  if (p_value_ACE_AE > 0.05) {
    # Extract AE model outputs
    current_h2 <- AESum$CI[1, 2]  # Heritability from AE model
    current_e2 <- AESum$CI[3, 2]  # Unique environmental variance from AE model

    
    # Confidence intervals for AE model
    # There is no AESum$CI --> print(AESum$CI) (09/10/24), try to figure out the matrix
    # We needed to compute out CIs in the twin model above 
    current_h2.CI.lower <- AESum$CI[1, 1]
    current_h2.CI.upper <- AESum$CI[1, 3]
    current_e2.CI.lower <- AESum$CI[3, 1]
    current_e2.CI.upper <- AESum$CI[3, 3]
    
    #print(ACESum) 

    
    # AE model does not have c2, so assign NA for shared environment
    current_c2 <- NA
    current_c2.CI.lower <- NA
    current_c2.CI.upper <- NA
    
    # Extract rMZ and rDZ correlations
    current_rMZ <- rMZ[2, 1]  # Correlation coefficient for MZ twins
    current_rDZ <- rDZ[2, 1]  # Correlation coefficient for DZ twins
    current_nMZ <- nrow(mzData)
    current_nDZ <- nrow(dzData)
    
    #Save model fit indices
    fullAIC <- ACEAEfit$AIC[1]
    fullminus2LL <- ACEAEfit$minus2LL[1]
    fulldf <- ACEAEfit$df[1]
    
    ACEAE_AIC <- ACEAEfit$AIC[2]
    ACEAE_minus2LL <- ACEAEfit$minus2LL[2]
    ACEAE_df <- ACEAEfit$df[2]
    ACEAE_diffLL <- ACEAEfit$diffLL[2]
    ACEAE_p <- ACEAEfit$p[2]
    
    AEE_AIC <- AE_Efit$AIC[2]
    AEE_minus2LL <- AE_Efit$minus2LL[2]
    AEE_df <- AE_Efit$df[2]
    AEE_diffLL <- AE_Efit$diffLL[2]
    AEE_p <- AE_Efit$p[2]
    
  } else {
    
    # If p-value <= 0.05, extract ACE model outputs
    current_h2 <- ACE_Path[1, 4]  # Heritability from ACE model
    current_c2 <- ACE_Path[1, 5]  # Shared environment (c2) from ACE model
    current_e2 <- ACE_Path[1, 6]  # Unique environmental variance from ACE model
    
    # Confidence intervals for ACE model
    current_h2.CI.lower <- ACESum$CI[1, 1]
    current_h2.CI.upper <- ACESum$CI[1, 3]
    current_c2.CI.lower <- ACESum$CI[2, 1]
    current_c2.CI.upper <- ACESum$CI[2, 3]
    current_e2.CI.lower <- ACESum$CI[3, 1]
    current_e2.CI.upper <- ACESum$CI[3, 3]
    
    # Extract rMZ and rDZ correlations
    current_rMZ <- rMZ[2, 1]
    current_rDZ <- rDZ[2, 1]
    current_nMZ <- nrow(mzData)
    current_nDZ <- nrow(dzData)
    
    #Save model fit indices
    fullAIC <- ACEAEfit$AIC[1]
    fullminus2LL <- ACEAEfit$minus2LL[1]
    fulldf <- ACEAEfit$df[1]
    
    ACEAE_AIC <- ACEAEfit$AIC[2]
    ACEAE_minus2LL <- ACEAEfit$minus2LL[2]
    ACEAE_df <- ACEAEfit$df[2]
    ACEAE_diffLL <- ACEAEfit$diffLL[2]
    ACEAE_p <- ACEAEfit$p[2]
    
    AEE_AIC <- AE_Efit$AIC[2]
    AEE_minus2LL <- AE_Efit$minus2LL[2]
    AEE_df <- AE_Efit$df[2]
    AEE_diffLL <- AE_Efit$diffLL[2]
    AEE_p <- AE_Efit$p[2]
    
    
    
  }
  
  # Print the results in the output file
  # currentVar is defined somewhere earlier in your script
  

  # Define current variable for results
  currentVar1 <- paste(currentVar,"1", sep = "")
  
  # Appending results to `uni_cont`
  uni_cont <- rbind(uni_cont, data.frame(
    Variable = currentVar, 
    nMZ_pairs = current_nMZ, 
    nDZ_pairs = current_nDZ, 
    rMZ = current_rMZ, 
    rDZ = current_rDZ,
    h2 = current_h2, 
    h2.CI.lower = current_h2.CI.lower, 
    h2.CI.upper = current_h2.CI.upper,
    c2 = current_c2, 
    c2.CI.lower = current_c2.CI.lower, 
    c2.CI.upper = current_c2.CI.upper,
    e2 = current_e2, 
    e2.CI.lower = current_e2.CI.lower, 
    e2.CI.upper = current_e2.CI.upper
  ))
  
  # Append the current model fit statistics to the `modelfits` data frame
  modelfits <- rbind(modelfits, data.frame(
    Variable = currentVar,
    Model = c("Full", "ACEAE", "AEE"),
    AIC = c(fullAIC, ACEAE_AIC, AEE_AIC),
    Minus2LL = c(fullminus2LL, ACEAE_minus2LL, AEE_minus2LL),
    DF = c(fulldf, ACEAE_df, AEE_df),
    DiffLL = c(NA, ACEAE_diffLL, AEE_diffLL),  # NA for "Full" model, no DiffLL for it
    P_value = c(NA, ACEAE_p, AEE_p)  # NA for "Full" model, no p-value for it
  ))
  
  # Print the results data frame to check
  print(modelfits)
  
  # Saving model fit results into a .txt file
  sink(paste(outFileStem, currentVar, ".txt", sep = ""), append = TRUE)
    
    cat("\n\nMODEL FITTING: Univariate Saturated\n\n")
    print(SatSumm)
    
    cat("\n\nMODEL FITTING: Univariate ACE\n\n")
    print(ACESum)
    
    cat("\n\nMODEL FITTING: Univariate AE\n\n")
    print(AESum)
    
    cat("\n\nMODEL FITTING: Univariate CE\n\n")
    print(CESum)
    
    cat("\n\nMODEL FITTING: Univariate E\n\n")
    print(ESum)
    
    cat("\nMODEL FITTING: Univariate comparative fit statistics\n(ACE/AE, ACE/CE, ACE/E)\n\n")
    print(
      rbind(
        mxCompare(ACEFit, AEFit)[2,],
        mxCompare(ACEFit, CEFit)[2,],
        mxCompare(ACEFit, EFit)[2,]
      ))
    
    cat("\nMODEL FITTING: Univariate comparative fit statistics\n(saturated/ACE)\n\n")
    print(mxCompare(SatFit, ACEFit))
    


    
    #write.csv(Nested.fit, paste(outFileStem, currentVar, "_nested_fit.csv", sep="")) 
    #write.csv(Nested.fit2, paste(outFileStem, currentVar, "_nested_fit_2.csv", sep="")) 
    
    
    # (Some p values from the submodel comparison are very small. Consider making them
    # human-readable with something like: lapply(valuesList, round, digits=3).)
    
    
    ### ---------------------------------------------------------------------------
    ### End loop
} # 

#Merge all the CIs into brackets below the estimate 
# Combine the variables and their CIs
# Define a function to format the estimates and CIs
combine_CI <- function(est, lower, upper) {
  # Ensure that all inputs are numeric
  est <- as.numeric(est)
  lower <- as.numeric(lower)
  upper <- as.numeric(upper)
  
  # Return the formatted string ensuring two decimal places for all values
  return(paste0(
    sprintf("%.2f", est), " (", 
    sprintf("%.2f", lower), ", ", 
    sprintf("%.2f", upper), ")"
  ))
}

# Apply the function to each variable and their corresponding CI columns
variables <- c("h2", "c2", "e2")

# Loop through each variable and create the CI column
for (var in variables) {
  # Dynamically generate the CI column names and apply the combine_CI function
  uni_cont[[paste0(var, "_CI")]] <- combine_CI(uni_cont[[var]], 
                                               uni_cont[[paste0(var, ".CI.lower")]], 
                                               uni_cont[[paste0(var, ".CI.upper")]])
}

# Check the resulting data frame
head(uni_cont)

  
  
# Save the results ####
write.csv(uni_cont, paste(outFileStem, "uni_ACE_cont_250826.csv", sep=""), row.names = FALSE)
write.xlsx(modelfits, paste(outFileStem, "uniACEcont_modelfit_250826.xlsx", sep=""))



# Reset all active sinks
while (sink.number() > 0) {
  sink()  # Close each active sink
  
}

  