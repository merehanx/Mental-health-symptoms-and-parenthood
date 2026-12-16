# -------------------------------------------------------------------------------
# Mental health problems and early parenthood
# Script 5 = Univariate ACE models for binary - Havechildbywave26
# Data file: Datasets/Earlyparenthood-LGCMscoresv2_171224.csv, missing values are 'NA', Data is wide (scores ending with 1= twin1, 2=twin2)
# Phenotype: Withchild: yes =1, no =0 
# Codes by: Yujing Lin
# Modified by Meredith Han 
# Modifications: Added AE, CE and E tetrachoric models 

# ----------------------------------------------------------------------------------------------------------------------
# Age-at-first-birth in Harden 2014 paper estimated in:
# Univariate twin analysis: A: 0% to 30%, C: 9% to 20%, E: 26% to 92%

# Install packages 
library(OpenMx)
library(psych)
library(foreign)
library(Hmisc)
library(ggplot2)
library(openxlsx)
library(MASS)
library(dplyr)   # load AFTER MASS so dplyr::select wins


setwd("/Users/meredith/Desktop/Early parenthood project/3. Data analysis")

outFileStem <- '/Users/meredith/Desktop/Early parenthood project/4. Results/Aim3-ACE twin models/Univariate/'

# Read in datafile 
data<- read.csv("Datasets/Earlyparenthood-LGCMscoresv4_240826.csv") # with value labels

# Data is currently DOUBLE ENTERED, so each family is included twice, twin 1 and twin 2's data are reversed each time
# This means the data are BOTH long and wide. This is for easy use-ability but is something to bear in mind when it comes to running analyses
# Need wide dataset to run twin analysis, convert the age-at-first-birth to wide with reversed data each time 
# Reshape to wide format using pivot_wider()

# For this analysis we will only be using Havechildbywave26 labelled as 0 and 1 (ignore those -90, -99)
data$Havechildbywave21[data$Havechildbywave21== -90 | data$Havechildbywave21 == -99] <- NA
data$Havechildbywave26[data$Havechildbywave26 == -90 | data$Havechildbywave26 == -99] <- NA


# List of columns to reverse within each zygosity group
### double enter all generated variables 

newnames = c("Havechildbywave26")

# Define the column names you want to work with
newnames = c("Havechildbywave26")  # Assuming 'withchild' is the original variable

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
oldnames = c("Havechildbywave26")

newnames = c("Havechildbywave261")

data2 <- data2 %>% rename_at(vars(oldnames), ~ newnames)

# View new column
table(data2$Havechildbywave261)
table(data2$Havechildbywave262)

#Why are we missing 4 obs from the 2nd column--------
# 4 families only have one twin 

#Identify rows with missing values 
missing_withchild2 <- data2 %>%
  filter(is.na(Havechildbywave262)) %>%
  dplyr::select(randomfamid, Havechildbywave261, Havechildbywave262)

# Filter the dataset to keep randomfamid values that appear only once (not part of a pair)
result <- data %>%
  group_by(randomfamid) %>%         # Group by randomfamid
  filter(n() == 1) %>%              # Keep only those randomfamid that appear once
  ungroup() %>%                     # Ungroup the data after filtering
  dplyr::select(randomfamid, Havechildbywave26)  # Select the relevant columns

# View the resulting dataset
print(result) #10 families only have 1 twin- we should maybe drop them 

#---Starting Binary Twin Analysis -------------------!!!IGNORE Warning messages

Binary_Vars <- c("Havechildbywave26") #Yes/No -Whether they have a child 


uni_binary <- data.frame(Variable = character(), Label = character(), 
                             nMZ_pairs = numeric(), nDZ_pairs = numeric(), 
                             rMZ = numeric(), rDZ = numeric(), 
                             h2=numeric(), h2.CI.lower=numeric(), h2.CI.upper=numeric(),
                             c2=numeric(), c2.CI.lower=numeric(), c2.CI.upper=numeric(),
                             e2=numeric(), e2.CI.lower=numeric(), e2.CI.upper=numeric(), 
                             stringsAsFactors = FALSE)



for (currentVar in Binary_Vars) {
  
  # currentVar <- Binary_Vars[2]

  ## report progress
  cat("\n", paste("--- Starting run for", currentVar, "- variable", which(Binary_Vars==currentVar), "of", length(Binary_Vars)), "---\n")
  
  selVars		<- paste(currentVar, c(1,2), sep="")
  
  Data <- dplyr::select(data2, selVars[1], selVars[2], "zygos")
  
  Data <- as.data.frame(Data, header=T) # this is a must
  
  # Ensure that the data are encoded as an ordered factor
  Data[selVars[1]] <- mxFactor(Data[selVars[1]], levels = 0:1, ordered = TRUE) # start with level 0 to level 1, so 2 levels
  Data[selVars[2]] <- mxFactor(Data[selVars[2]], levels = 0:1, ordered = TRUE)
  
  require (psych)
  
  table(Data[selVars[1]])
  table(Data[selVars[2]])
  
  # class(Data[,1])
  # class(Data[,2])
  
  Data <- na.omit(Data)
  
  
  mzData <- subset(Data, zygos==1, selVars)
  dzData <- subset(Data, zygos==2, selVars)
  
  mxLabels <- function(x, matrix, nv=1){
	lab <- list()
		switch(matrix,
			Lower=
			for(i in 1:nv){
				lab[[i]] <- paste(rep(as.character(x), nv-(i-1)), paste(i:nv,i,sep=""), sep="")
			},
			Diag=
			for(i in 1:nv){
				lab[[i]] <- paste(as.character(x), paste(i, i, sep=""), sep="")
			},
			Full=
			for(i in 1:nv){
				lab[[i]] <- paste(rep(as.character(x),nv), paste(1:nv, i, sep=""), sep="")
			},
			stop("Wrong type of matrix")
			)
		labs <- unlist(lapply(lab,c))
	return(labs)	
  }

  nv <- 1
  ntv <- nv*2
  nlower <-nv*(nv+1)/2 

  # empirical estimatation of starting values
  fits <- list()
  LL <- rep( NA, ntv )


  for(j in seq_len( 10 )) {
    stValth1Mz <- runif( nlower, 0, 2 )
    stValcorMz <- runif( nlower, -0.9999, 0.9999 )
    stValth1Dz <- runif( nlower, 0, 2 )
    stValcorDz <- runif( nlower, -0.9999, 0.9999 )
    }


 #1. Specify and Run Saturated Model (Tetrachoric correlations) with RawData and Matrix-style Input
  # -----------------------------------------------------------------------
  twinSatModelsim <- mxModel("twinSatsim",
  mxModel("MZ",
    # Matrix & Algebra for expected means vector (SND), Thresholds and correlation
	  mxMatrix( type="Zero", nrow=1, ncol=nv, name="M" ),
	  mxAlgebra( expression= cbind(M,M), name="expMean" ),
	  mxMatrix(type="Full", nrow=1, ncol=ntv, free=TRUE, values=stValth1Mz, name="expThreMZ", dimnames=list('th1',selVars) ),
	  mxMatrix(type="Stand", nrow=2, ncol=2, free=T, values=stValcorMz, lbound=-.99, ubound=.99, name="expCorMZ"), 
 	  mxData(mzData, type="raw"),
 	  mxFIMLObjective( covariance="expCorMZ", means="expMean", dimnames=selVars, thresholds="expThreMZ" )),
 	
	  mxModel("DZ",
    # Matrix & Algebra for expected means vector (SND), Thresholds and correlation
	  mxMatrix( type="Zero", nrow=1, ncol=nv, name="M" ),
	  mxAlgebra( expression= cbind(M,M), name="expMean" ),
	  mxMatrix( type="Full", nrow=1, ncol=ntv, free=TRUE, values=stValth1Dz, name="expThreDZ", dimnames=list('th1',selVars)),
	  mxMatrix(type="Stand", nrow=2, ncol=2, free=T, values=stValcorDz, lbound=-.99, ubound=.99, name="expCorDZ"), 
 	  mxData(dzData, type="raw"),
 	  mxFIMLObjective( covariance="expCorDZ", means="expMean", dimnames=selVars, thresholds="expThreDZ" )),
 	  mxAlgebra( MZ.objective + DZ.objective, name="n2sumll" ),
 	  mxAlgebraObjective("n2sumll"),
 	  mxCI(c("MZ.expCorMZ", "DZ.expCorDZ")) 
  ) 

  # I use tryCatch function to prevent "RED" codes breaking  me out of the loop


  twinSatModelsim_Fit <- mxRun(twinSatModelsim,intervals=FALSE, suppressWarnings=FALSE, unsafe=TRUE )
  
  
  # collect all fit vales
  fits[[ j ]] <- summary( twinSatModelsim_Fit )

	  # usually the "RED" code likelihoods should be huge but just to be on the safe side I replace them with missing values
	  for( k in 1:length( fits )){
		  ifelse( as.logical( grep( "RED", fits[[ k ]]$npsolMessage )) == TRUE, fits[[ k ]]$Minus2LogLikelihood <- NA, fits[[ k ]]$Minus2LogLikelihood <- fits[[ 1 ]]$Minus2LogLikelihood )
	  }
  # extract -2 log likelihoods
  LL[ j ] <- fits[[ j ]]$Minus2LogLikelihood



  # identify which runs resolved to the global minimum
  gmin <- grep( min( LL, na.rm=T ), LL )

  # extract the best estimates and round them to two decimals
  stVal <- round( fits[[ gmin[ 1 ]]]$parameters$Estimate, 2 )

	  stValth1Mz <- stVal[ 1:2 ]
	  stValcorMz <- stVal[ 3 ]
	  stValth1Dz <- stVal[ 4:5 ]
	  stValcorDz <- stVal[ 6 ]

  twinSatModel <- mxModel( 
	  twinSatModelsim,
	  name="twinSatModel" )

  twinSatFit <- mxRun(twinSatModel,intervals=F)

  print( "-------------------------------------------" )

  

  # Generate Saturated Model Output
  # -----------------------------------------------------------------------
  ExpThresholdsMZ <- mxEval(MZ.expThreMZ, twinSatFit)
  ExpThresholdsMZ
  ExpTetraCorMZ <-mxEval(MZ.expCorMZ, twinSatFit)
  ExpTetraCorMZ
  ExpThresholdsDZ <- mxEval(DZ.expThreDZ, twinSatFit)
  ExpThresholdsDZ
  ExpTetraCorDZ <-mxEval(DZ.expCorDZ, twinSatFit)
  ExpTetraCorDZ
  LL_Sat <- mxEval(objective, twinSatFit)
  LL_Sat

  #2. Specify and Run Saturated SubModel 1 equating Thresholds across Twin 1 and Twin 2 within zyg group
  # -----------------------------------------------------------------------

  twinSatSub1 <- twinSatModel
  twinSatSub1$MZ$expThreMZ <- mxMatrix(type="Full", nrow=1, ncol=2, free=T, stValth1Mz[1] , label="threMZ", name="expThreMZ", dimnames=list('th1',selVars))
  twinSatSub1$DZ$expThreDZ <- mxMatrix(type="Full", nrow=1, ncol=2, free=T, stValth1Dz[1], label="threDZ", name="expThreDZ", dimnames=list('th1',selVars))
  twinSatSub1Fit <- mxRun(twinSatSub1)
  twinSatSub1Summ <- summary(twinSatSub1Fit)
  twinSatSub1Summ


  # Generate Saturated Sub 1 Model Output
  # -----------------------------------------------------------------------
  ExpThresholdsMZ <- mxEval(MZ.expThreMZ, twinSatSub1Fit)
  ExpThresholdsMZ
  ExpTetraCorMZ <-mxEval(MZ.expCorMZ, twinSatSub1Fit)
  ExpTetraCorMZ
  ExpThresholdsDZ <- mxEval(DZ.expThreDZ, twinSatSub1Fit)
  ExpThresholdsDZ
  ExpTetraCorDZ <-mxEval(DZ.expCorDZ, twinSatSub1Fit)
  ExpTetraCorDZ
  LL_SatSub1 <- mxEval(objective, twinSatSub1Fit)
  LL_SatSub1


  #3. Specify and Run Saturated SubModel 2 equating Thresholds across Twin 1 and Twin 2 AND zyg group
  # -----------------------------------------------------------------------

  twinSatSub2 <- twinSatModel
  twinSatSub2$MZ$expThreMZ <- mxMatrix(type="Full", nrow=1, ncol=2, free=T, stValth1Mz[1], label="thre", name="expThreMZ", dimnames=list('th1',selVars))
  twinSatSub2$DZ$expThreDZ <- mxMatrix(type="Full", nrow=1, ncol=2, free=T, stValth1Mz[1], label="thre", name="expThreDZ", dimnames=list('th1',selVars))
  twinSatSub2Fit <- mxRun(twinSatSub2)
  twinSatSub2Summ <- summary(twinSatSub2Fit)
  twinSatSub2Summ
  
  # Generate Saturated Sub 2 Model Output
  # -----------------------------------------------------------------------
  ExpThresholdsMZ <- mxEval(MZ.expThreMZ, twinSatSub2Fit)
  ExpThresholdsMZ
  ExpTetraCorMZ <-mxEval(MZ.expCorMZ, twinSatSub2Fit)
  ExpTetraCorMZ
  ExpThresholdsDZ <- mxEval(DZ.expThreDZ, twinSatSub2Fit)
  ExpThresholdsDZ
  ExpTetraCorDZ <-mxEval(DZ.expCorDZ, twinSatSub2Fit)
  ExpTetraCorDZ
  LL_SatSub2 <- mxEval(objective, twinSatSub2Fit)
  LL_SatSub2
  

  # Print Comparative Fit Statistics for Saturated Models
  # ---------------------------------------------------------------------
  SatNested <- list(twinSatSub1Fit, twinSatSub2Fit)
  mxCompare(twinSatFit,SatNested)


  ## Empirical estimation of starting values

  fits <- list()
  LL <- rep( NA, ntv )
  for( j in seq_len( 10 )){
	  stVala <- runif( nlower, 0, 2 )
	  stValc <- runif( nlower, 0, 2 )
  	stVale <- runif( nlower, 0, 2 )
  	stValthr <- runif( nv, 0, 2 )
	  la <- mxLabels( "a", "Lower", nv )
	  lc <- mxLabels( "c", "Lower", nv )
	  le <- mxLabels( "e", "Lower", nv )
	  }


  # Fit ACE Model with RawData and Matrices Input, ONE overall Threshold
  # ---------------------------------------------------------------------
  univACEOrdModelsim <- mxModel("univACEOrdsim",
      mxModel("ACE",
      # Matrices a, c, and e to store a, c, and e path coefficients
          mxMatrix( type="Full", nrow=nv, ncol=nv, free=TRUE, values=stVala, label=la, name="a" ),
          mxMatrix( type="Full", nrow=nv, ncol=nv, free=TRUE, values=stValc, label=lc, name="c" ),
          mxMatrix( type="Full", nrow=nv, ncol=nv, free=TRUE, values=stVale, label=le, name="e" ),
      # Matrices A, C, and E compute variance components
          mxAlgebra( expression=a %*% t(a), name="A" ),
          mxAlgebra( expression=c %*% t(c), name="C" ),
          mxAlgebra( expression=e %*% t(e), name="E" ),
      # Algebra to compute total variances and standard deviations (diagonal only)
          mxAlgebra( expression=A+C+E, name="V" ),
          mxMatrix( type="Iden", nrow=nv, ncol=nv, name="I"),
          mxAlgebra( expression=solve(sqrt(I*V)), name="sd"),
      # Constraint on variance of ordinal variables
          mxConstraint( V == I, name="Var1"),
        
      # Computing standardised Cholesky parameters (unsquared)
    	  mxAlgebra( expression=sd %*% a, name="sta" ),
    	  mxAlgebra( expression=sd %*% c, name="stc" ),
    	  mxAlgebra( expression=sd %*% e, name="ste" ),
    	
      # Squaring standardised cholesky parameters to indicate % of variance explained - dot product multiplication
    	  mxAlgebra( expression=sta * sta, name="a2" ),
    	  mxAlgebra( expression=stc * stc, name="c2" ),
    	  mxAlgebra( expression=ste * ste, name="e2" ),
    
    # Computing standardised components of variance
   		  mxAlgebra( expression=A/V, name="A2" ),
   		  mxAlgebra( expression=C/V, name="C2" ),
   		  mxAlgebra( expression=E/V, name="E2" ),        
        
      # Matrix & Algebra for expected means vector
          mxMatrix( type="Zero", nrow=1, ncol=nv, name="M" ),
          mxAlgebra( expression= cbind(M,M), name="expMean" ),
          mxMatrix( type="Full", nrow=1, ncol=nv, free=TRUE, values=stValthr, label="thre", name="T" ),
          mxAlgebra( expression= cbind(T,T), dimnames=list('th1',selVars), name="expThre" ),
      # Algebra for expected variance/covariance matrix in MZ
          mxAlgebra( expression= rbind  ( cbind(A+C+E , A+C),
                                        cbind(A+C   , A+C+E)), name="expCovMZ" ),
      # Algebra for expected variance/covariance matrix in DZ, note use of 0.5, converted to 1*1 matrix
          mxAlgebra( expression= rbind  ( cbind(A+C+E     , 0.5%x%A+C),
                                        cbind(0.5%x%A+C , A+C+E)),  name="expCovDZ" ) 
                                        ),
      mxModel("MZ",
          mxData( observed=mzData, type="raw" ),
          mxFIMLObjective( covariance="ACE.expCovMZ", means="ACE.expMean", dimnames=selVars, thresholds="ACE.expThre" )
      ),
      mxModel("DZ", 
          mxData( observed=dzData, type="raw" ),
          mxFIMLObjective( covariance="ACE.expCovDZ", means="ACE.expMean", dimnames=selVars, thresholds="ACE.expThre" )
      ),
      mxAlgebra( expression=MZ.objective + DZ.objective, name="n2sumll" ),
      mxAlgebraObjective("n2sumll"),
      mxCI(c('ACE.A', 'ACE.C', 'ACE.E', 'ACE.A2', 'ACE.C2', 'ACE.E2', 'ACE.expThre'))
  )

  # I use tryCatch function to prevent "RED" codes breaking  me out of the loop
  univACEOrdModelsim_Fit <- mxRun(univACEOrdModelsim,intervals=FALSE, suppressWarnings=FALSE, unsafe=TRUE )
  
  # collect all fit vales
  fits[[ j ]] <- summary( univACEOrdModelsim_Fit )

	  # usually the "RED" code likelihoods should be huge but just to be on the safe side I replace them with missing values
	  for( k in 1:length( fits )){
		  ifelse( as.logical( grep( "RED", fits[[ k ]]$npsolMessage )) == TRUE, fits[[ k ]]$Minus2LogLikelihood <- NA, fits[[ k ]]$Minus2LogLikelihood <- fits[[ 1 ]]$Minus2LogLikelihood )
	  }
  # extract -2 log likelihoods
  LL[ j ] <- fits[[ j ]]$Minus2LogLikelihood

  # identify which runs resolved to the global minimum
  gmin <- grep( min( LL, na.rm=T ), LL )

  # extract the best estimates and round them to two decimals
  stVal <- round( fits[[ gmin[ 1 ]]]$parameters$Estimate, 2 )

	  stVala <- stVal[ 1:nlower ]
	  stValc <- stVal[ (nlower+1):(nlower*2) ]
	  stVale <- stVal[ (nlower*2+1):(nlower*3) ]
	  stValthr <- stVal[ (nlower*3+1):(nlower*3+nv) ]
	
	  la <- mxLabels( "a", "Lower", nv )
	  lc <- mxLabels( "c", "Lower", nv )
	  le <- mxLabels( "e", "Lower", nv )

  univACEOrdModel <- mxModel( 
	  univACEOrdModelsim,
  	name="univACEOrdModel" )

  univACEOrdFit <- mxRun(univACEOrdModel,intervals=TRUE)

  univACEOrdFit

  print( "-------------------------------------------" )

  univACEOrdSumm <- summary(univACEOrdFit)
  
  LL_ACE <- mxEval(objective, univACEOrdFit)
  LL_ACE

  ## generate ACE output
  univACEOrdSumm$CI[1,2] #h2
  univACEOrdSumm$CI[2,2] #C2
  univACEOrdSumm$CI[3,2] #E2
  
  univACEOrdFit@output$estimate #ACEestimates, Ask yujing what thre means 
  univACEOrdFit@output

  
  ## -----------------------------------------------------------------------
  ## 5. Specify and run sub-model: AE #running this because for continuous age-at-first-birth cont, this is best model 
  
  AEModel		<-mxModel(univACEOrdFit, name="AE")
  AEModel		<-omxSetParameters(univACEOrdFit, labels="c11", free=F, values=0 ) #Dropping C here 
  AEFit		<-mxRun(AEModel, intervals=T,suppressWarnings=FALSE, unsafe=TRUE )
  AESum		<- summary(AEFit)

  AE_Estimate<-round(AEFit@output$estimate)
  
  AEFit@output$estimate
  
  ## generate ACE output
  AESum$CI[1,2] #h2
  AESum$CI[3,2] #C2
  AESum
  
  AESum$intervals

  ACEAEfit <- mxCompare(univACEOrdFit, AEFit) #ACE better fit, p <0.05
  
  #We need DFLL estimates in comparisons with saturated model
  satACE <- (mxCompare(twinSatFit, univACEOrdFit))
  
  
  ## -----------------------------------------------------------------------
  ## 5. Specify and run sub-model: E 
  
  EModel		<-mxModel(univACEOrdFit, name="E")
  EModel		<-omxSetParameters(univACEOrdFit, labels=c("a11","c11"), free=F, values=0 )
  
  EFit		<-mxRun(EModel, intervals=T,suppressWarnings=FALSE, unsafe=TRUE )
  ESum		<- summary(EFit)
  
  E_Estimate<-round(AEFit@output$estimate)
  
  AE_Efit <- mxCompare(AEFit, EFit) #ACE better fit, p <0.05
  
  


  # ----------------------------------------------------------------------------------------------------------------------
  # Output
  
  mzData[,1] <- as.numeric(mzData[,1])
  mzData[,2] <- as.numeric(mzData[,2])
  
  dzData[,1] <- as.numeric(dzData[,1])
  dzData[,2] <- as.numeric(dzData[,2])
  
  nMZ_pairs <- nrow(mzData)
  nDZ_pairs <- nrow(dzData)
  
  current_nMZ <- nMZ_pairs
  current_nDZ <- nDZ_pairs
  
  # Extract Descriptive results: rMZ and rDZ 
  # tetrachoric
  # ExpTetraCor= Tetra Cor
  rMZ <- ExpTetraCorMZ[1,2]
  rDZ <- ExpTetraCorDZ[1,2]
  
  current_rMZ <- rMZ
  current_rDZ <- rDZ
  
  current_h2<-univACEOrdSumm$CI[1,2]
  current_c2<-univACEOrdSumm$CI[2,2]
  current_e2<-univACEOrdSumm$CI[3,2]
  
  current_h2.CI.lower <- univACEOrdSumm$CI[1,1]
  current_h2.CI.upper <- univACEOrdSumm$CI[1,3]
  
  current_c2.CI.lower <- univACEOrdSumm$CI[2,1]
  current_c2.CI.upper <- univACEOrdSumm$CI[2,3]
  
  current_e2.CI.lower <- univACEOrdSumm$CI[3,1]
  current_e2.CI.upper <- univACEOrdSumm$CI[3,3]
  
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
  

  
  #----Saving output---------------
  
    currentVar1 <- paste(currentVar,"1", sep = "")
  # There won't be any labels b/c all the binary variables are composites created from the raw data
  # This is kept so the data can be cbind with continuous variables with the same column names 
  
  # Appending results to `uni_binary`
  uni_binary <- rbind(uni_binary, data.frame(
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
  
  # Appending results to `modelfitstats`
   modelfits <- data.frame(
    Model = c("Full", "ACEAE", "AEE"),
    AIC = c(fullAIC, ACEAE_AIC, AEE_AIC),
    Minus2LL = c(fullminus2LL, ACEAE_minus2LL, AEE_minus2LL),
    DF = c(fulldf, ACEAE_df, AEE_df),
    DiffLL = c(NA, ACEAE_diffLL, AEE_diffLL),  # NA for "Full" model, no diffLL for it
    P_value = c(NA, ACEAE_p, AEE_p)  # NA for "Full" model, no p-value for it
  )
  
  # Print the results data frame to check
  print(modelfits)

  
  # Saving model fit results into a .txt file
  sink(paste(outFileStem, currentVar, ".txt", sep = ""), append = TRUE)
  
  cat("\n\nMODEL FITTING: Univariate ACE \n\n")
  print(univACEOrdSumm)
  
  cat("\n\nMODEL FITTING: Univariate AE \n\n")
  print(AESum)

  cat("\nMODEL FITTING: Univariate comparative fit statistics\n(saturated/ACE)\n\n")
  print(mxCompare(twinSatFit, univACEOrdFit))
  
  cat("\nMODEL FITTING: Univariate comparative fit statistics\n(saturated/ACE)\n\n")
  print(mxCompare(univACEOrdFit, AEFit))
  
  sink()
  
  #write.csv(Nested.fit, paste(outFileStem, currentVar, "_nested_fit.csv", sep="")) 
  #write.csv(Nested.fit2, paste(outFileStem, currentVar, "_nested_fit_2.csv", sep="")) 
  
  
}


# Save the results ####
write.csv(uni_binary, paste(outFileStem, "uniACEwithchild_250826_binary.csv", sep=""))
write.xlsx(modelfits, paste(outFileStem, "uniACEwithchild_modelfit_250826_binary.xlsx", sep=""))





