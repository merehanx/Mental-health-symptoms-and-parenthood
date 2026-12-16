# -------------------------------------------------------------------------------
# SCRIPT: BivACE Cont-Ord.R  (TM and Fruhling summer school)
# Script 6 Bivariate Twin model to estimate causes of variation/covariation (ACE) for a continuous and ordinal trait  
# Data file: Datasets/Earlyparenthood-LGCMscores.csv, missing values are 'NA', Data is wide (scores ending with 1= twin1, 2=twin2)
# Phenotype: With child: emotional intercept x3 reporters, emotional slope x3 reporters, externalizing intercept x3 reporters, externalizing slope x3 reporters
# Zygosity variable: 	zyg (1=MZ, 2=DZ)
# Phenotypes:	Havechildbywave26 (yes/no) and mental health 
# Notes: Bivariate models ppt Fruhling Rijsdijk
# Meredith Han edits: Loop analysis 
# !Tried to run a C only model for ext and int parent-report intercept but did not converge 

# ---------------------------------------------------------------------------------

# Install packages 
library(OpenMx)
library(psych)
library(foreign)
library(Hmisc)
library(dplyr)
library(ggplot2)
library(openxlsx)#write.xlsx 


# Prepare Data 
setwd("/Users/meredith/Desktop/Early parenthood project/3. Data analysis")
outFileStem <- '/Users/meredith/Desktop/Early parenthood project/4. Results/Aim3-ACE twin models/Bivariate/'

# Read in datafile 
data<- read.csv("Datasets/Earlyparenthood-LGCMscoresv4_240826.csv") # with value labels

# Z-standardize the variables 
vars = c("Extinterceptparent", "Extinterceptself", "Extinterceptteacher", "Extslopeparent", "Extslopeself", "Extslopeteacher","Emointerceptparent", "Emointerceptself", "Emointerceptteacher", 
         "Emoslopeparent", "Emoslopeself", "Emoslopeteacher")

# Not z-standardised
data[vars] <- scale(data[vars])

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
describe(data2$Emointerceptparent_slopeparent1)

describe(data2$Havechildbywave262)
sum(is.na(data2$Havechildbywave262))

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

# Create a loop so we are running bivariate twin model on loop with the same ordinal variable- with child 
# We will run bivariate model for all variables but just provide results in the ms for those that sig* associated with Havechildbywave26
# 110325 --> Only including variables which were significant in the cox regression 

# 10 continuous (significant Cox predictors only; updated 04/11/26)
# Removed: Emoslopeteacher (p=0.09, wide CI due to multicollinearity), Emoslopeparent (p=0.57)
Cont_Vars <- c("Extinterceptparent", "Extinterceptself", "Extinterceptteacher",
               "Extslopeparent", "Extslopeself", "Extslopeteacher",
               "Emointerceptparent", "Emointerceptself", "Emointerceptteacher",
               "Emoslopeself")

Ord_Vars <- c("Havechildbywave26")

# Declare Ordinal variables Mx Factors:
data2$Havechildbywave261 <- mxFactor(data2$Havechildbywave261, levels=c(0:1), labels=c(0:1), NA, ordered = TRUE)
data2$Havechildbywave262 <- mxFactor(data2$Havechildbywave262, levels=c(0:1), labels=c(0:1), NA, ordered = TRUE)

describe(data2$Havechildbywave261)
describe(data2$Havechildbywave262)


# Assuming `Biv_cont` is initialized outside the loop
Biv_cont <- data.frame()  # Initialize this only once
Biv_cont <- data.frame(Variable = character(), 
                       nMZ_pairs = numeric(), nDZ_pairs = numeric(), 
                       rPh =numeric(),rPh.CI.lower=numeric(),rPh.CI.upper=numeric(),
                       h21=numeric(), h21.CI.lower=numeric(), h21.CI.upper=numeric(),
                       c21=numeric(), c21.CI.lower=numeric(), c21.CI.upper=numeric(),
                       e21=numeric(), e21.CI.lower=numeric(), e21.CI.upper=numeric(), 
                       h22=numeric(), h22.CI.lower=numeric(), h22.CI.upper=numeric(),
                       c22=numeric(), c22.CI.lower=numeric(), c22.CI.upper=numeric(),
                       e22=numeric(), e22.CI.lower=numeric(), e22.CI.upper=numeric(),
                       Ra=numeric(),  Ra.CI.lower=numeric(), Ra.CI.upper=numeric(),
                       Rc=numeric(),  Rc.CI.lower=numeric(), Rc.CI.upper=numeric(),
                       Re=numeric(),  Re.CI.lower=numeric(), Re.CI.upper=numeric(),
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




# Bivariate twin analysis for cont-ord variables ####
### ---------------------------------------------------------------------------
### Start loop (repeat for each variable in Cont_Vars)

# Bivariate twin analysis for cont-ord variables ####
### Start loop for each variable in Cont_Vars
for (i in 1:length(Cont_Vars)) {
  currentVar <- Cont_Vars[i]  # Correctly assign the current continuous variable from the loop
  
  # Report progress
  cat("\n", paste("--- Starting run for", currentVar, "- variable", i, "of", length(Cont_Vars)), "---\n")
  
  # Dynamically create the selVars vector based on current continuous variable and ordinal variable
  selVars <- c(paste(currentVar, 1, sep=""),        # First twin's continuous variable
               paste("Havechildbywave26", 1, sep=""),  # First twin's ordinal variable
               paste(currentVar, 2, sep=""),        # Second twin's continuous variable
               paste("Havechildbywave26", 2, sep=""))  # Second twin's ordinal variable
  
  nv	<- 2			# number of variables for a twin 
  ntv	<- 2*nv		# number of variables for a pair 
  
  # Select MZ and DZ data
  mzData <- subset(data2, zygos == 1, selVars)
  dzData <- subset(data2, zygos == 2, selVars)

  
  mzData <- na.omit(mzData)
  dzData <- na.omit(dzData)

  

# Note: ordinal variable(s) must be selected as last
#selVars	<- c('Extinterceptparent1','Havechildbywave261', 'Extinterceptparent2', 'Havechildbywave262')
# Descriptive Statistics of data by zygosity group
#describe(mzData)
#describe(dzData)
  

# -----------------------------------------------------------------------------------------------------------------------------------
# 1)	For simplicity, we'll start with a 
#	Bivariate Constrained Saturated Model (Gaussian Decomposition): 
#	Equal Means & Variances across Twin Order & zyg group
#	One overall set of Within-person cross-trait correlations (rPh)
#	Symmetric xtwin-xtrait cor matrices in MZ and DZ group 
#	One overall threshold on the Havechildbywave26 liability
# --------------------------------------------------------------------------------------------

# these are start values for the correlation matrices
svMZ	<-c(-.2,.6,-.1,-.1,.8,-.2)
svDZ	<-c(-.2,.2,-.1,-.1,.5,-.2)

# Matrix & Algebra for expected means and covariances 
Mean	<-mxMatrix( "Full", 1, ntv, free=c(T,F,T,F), values=c(3.5,0,3.5,0), labels=c("m1",NA,"m1",NA), name="ExpMean" )
Tr	<-mxMatrix( "Full", nrow=1, ncol=2, free=T, values=1.4, labels=c("TH","TH"), lbound=-4, ubound=4, name="ExpThres")
sd	<-mxMatrix( "Diag", ntv, ntv, free=c(T,F,T,F), values=c(1.4,1,1.4,1),labels=c("s1",NA,"s1",NA), name="SD" )
Cormz	<-mxMatrix( "Stand", ntv, ntv, free=T, values=svMZ, labels=c("rPh","rMZ1","MZxtxt","MZxtxt","rMZ2","rPh"),name="MZCor") 
Cordz	<-mxMatrix( "Stand", ntv, ntv, free=T, values=svDZ, labels=c("rPh","rDZ1","DZxtxt","DZxtxt","rDZ2","rPh"),name="DZCor") 

CovMZ	<-mxAlgebra( expression=SD %*% MZCor %*% t(SD), name="ExpCovMZ" )
CovDZ	<-mxAlgebra( expression=SD %*% DZCor %*% t(SD), name="ExpCovDZ" )

# Data objects for Multiple Groups
dataMZ   <- mxData( observed=mzData, type="raw" )
dataDZ   <- mxData( observed=dzData, type="raw" )


#Change output here
# Objective objects for Multiple Groups
objMZ	<- mxExpectationNormal( covariance="ExpCovMZ", means="ExpMean", dimnames=selVars, thresholds="ExpThres", threshnames=c("Havechildbywave261","Havechildbywave262")  )
objDZ	<- mxExpectationNormal( covariance="ExpCovDZ", means="ExpMean", dimnames=selVars, thresholds="ExpThres", threshnames=c("Havechildbywave261","Havechildbywave262")  )

fitFunction <- mxFitFunctionML()

# Combine Groups
modelMZ	<- mxModel( Mean, Tr, sd, Cormz, CovMZ, dataMZ, objMZ, fitFunction, name="MZ")
modelDZ	<- mxModel( Mean, Tr, sd, Cordz, CovDZ, dataDZ, objDZ, fitFunction, name="DZ")
minus2ll	<- mxAlgebra( expression=MZ.objective + DZ.objective, name="m2LL" )
obj		<- mxFitFunctionAlgebra( "m2LL" )
Conf1		<- mxCI (c ('MZ.MZCor[2,1]', 'MZ.MZCor[3,1]', 'MZ.MZCor[4,1]', 'MZ.MZCor[4,2]') )
Conf2		<- mxCI (c ('DZ.DZCor[3,1]', 'DZ.DZCor[4,1]', 'DZ.DZCor[4,2]') )
SatGModel 	<- mxModel( "SatG", modelMZ, modelDZ, minus2ll, obj, Conf1, Conf2)
# -------------------------------------------------------------------------------------------------------------------------------
# 1)	RUN Constrained Saturated Model (Gaussian Decomposition)
SatFit	<- mxTryHardOrdinal( SatGModel, greenOK = TRUE, checkHess = FALSE, finetuneGradient=FALSE, exhaustive=TRUE, OKstatuscodes=c(0,1,5,6), wtgcsv=c("prev"),intervals=T, extraTries=5)
(SatSum	<- summary(SatFit))

# Generate SatGModel Output
round(SatFit@output$estimate,4)

mxEval(MZ.SD, SatFit$MZ)
mxEval(MZ.ExpMean, SatFit)
mxEval(MZ.ExpCovMZ, SatFit)
mxEval(DZ.ExpCovDZ, SatFit)


# -----------------------------------------------------------------------------------------------------------------------------------
# 2)	Specify ACE Model, with ONE overall set of Means, ONE overall Threshold on Havechildbywave26 liability
# -----------------------------------------------------------------------------------------------------------------------------------
# Matrices to store a, c, and e Path Coefficients
# Constrain Ra, Rc, Re to only positive values 
# Sometimes if a, c or e is negative, this would lead to a negative rph
# Rph would then be positive (mirroring cox reg)

pathA	<- mxMatrix( type="Lower", nrow=nv, ncol=nv, free=TRUE, values=c(1,-.3,.8), labels=c("a11", "a21", "a22"),  name="a" ) 
pathC	<- mxMatrix( type="Lower", nrow=nv, ncol=nv, free=TRUE, values=c(1,-.3,.8), labels=c("c11", "c21", "c22"), name="c" )
pathE	<- mxMatrix( type="Lower", nrow=nv, ncol=nv, free=TRUE, values=c(1,-.3,.8), labels=c("e11", "e21", "e22"), name="e" )

# Matrix for expected Means and Thresholds
Mean	<-mxMatrix( "Full", 1, ntv, free=c(T,F,T,F), values=c(3.7,0,3.7,0), labels=c("m1",NA,"m1",NA), name="ExpMean" )
Tr	<-mxMatrix( "Full", nrow=1, ncol=2, free=T, values=1.6, labels=c("TH","TH"), name="ExpThres") #Original script constrained the lbound and Ubound to -4 and 4 -not sure why

# Matrices generated to hold A, C, and E computed Variance Components
covA	<- mxAlgebra( expression=a %*% t(a), name="A" )
covC	<- mxAlgebra( expression=c %*% t(c), name="C" ) 
covE	<- mxAlgebra( expression=e %*% t(e), name="E" )

# Algebra to compute standardized variance components
covP	<- mxAlgebra( expression=A+C+E, name="V" ) 
StA	<- mxAlgebra( expression=A/V, name="h2")
StC	<- mxAlgebra( expression=C/V, name="c2")
StE	<- mxAlgebra( expression=E/V, name="e2")

# Algebra to compute Phenotypic, A, C & E correlations
matI	<- mxMatrix( type="Iden", nrow=nv, ncol=nv, name="I")
rph	<- mxAlgebra( expression= solve(sqrt(I*V)) %*% V %*% solve(sqrt(I*V)), name="Rph")
rA	<- mxAlgebra( expression= solve(sqrt(I*A)) %*% A %*% solve(sqrt(I*A)), name="Ra" )
rC	<- mxAlgebra( expression= solve(sqrt(I*C)) %*% C %*% solve(sqrt(I*C)), name="Rc" )
rE	<- mxAlgebra( expression= solve(sqrt(I*E)) %*% E %*% solve(sqrt(I*E)), name="Re" )

# Constraint on total variance of Ordinal variable (A+C+E=1)
varL	<- mxConstraint( expression=V[2,2]==1, name="L" )

# Algebra to compute Rph-A, Rph-C & Rph-E between Havechildbywave26-[Mental Health variable] 
rphace<- mxAlgebra( expression= cbind ((sqrt(h2[1,1])*Ra[2,1]*sqrt(h2[2,2])),  
                                         (sqrt(c2[1,1])*Rc[2,1]*sqrt(c2[2,2])), 
                                         (sqrt(e2[1,1])*Re[2,1]*sqrt(e2[2,2])) ), name="RphACE" )

# Algebra for expected Variance/Covariance Matrices in MZ & DZ twins
covMZ	<- mxAlgebra( expression= rbind( cbind(A+C+E , A+C),
                                       cbind(A+C  , A+C+E)), name="ExpCovMZ" )
covDZ	<- mxAlgebra( expression= rbind( cbind(A+C+E      , 0.5%x%A+C),
                                       cbind(0.5%x%A+C , A+C+E)), name="ExpCovDZ" )
# Data objects for Multiple Groups
dataMZ   <- mxData( observed=mzData, type="raw" )
dataDZ   <- mxData( observed=dzData, type="raw" )

# Objective objects for Multiple Groups
objMZ	<- mxExpectationNormal( covariance="ExpCovMZ", means="ExpMean", dimnames=selVars, thresholds="ExpThres", threshnames=c("Havechildbywave261","Havechildbywave262")  )
objDZ	<- mxExpectationNormal( covariance="ExpCovDZ", means="ExpMean", dimnames=selVars, thresholds="ExpThres", threshnames=c("Havechildbywave261","Havechildbywave262")  )

fitFunction <- mxFitFunctionML()

# Combine Groups
pars		<- list( pathA, pathC, pathE, covA, covC, covE, covP, StA, StC, StE, matI, rph, rA, rC, rE, rphace, Mean, Tr )
modelMZ	<- mxModel( pars, covMZ, dataMZ, objMZ, fitFunction,varL, name="MZ" )
modelDZ	<- mxModel( pars, covDZ, dataDZ, objDZ, fitFunction, name="DZ" )
minus2ll	<- mxAlgebra( expression=MZ.objective + DZ.objective, name="m2LL" )
obj		<- mxFitFunctionAlgebra( "m2LL" )
Conf1		<- mxCI (c ('h2[1,1]', 'h2[2,2]', 'c2[1,1]', 'c2[2,2]', 'e2[1,1]', 'e2[2,2]') )
Conf2		<- mxCI (c ('Rph[2,1]', 'Ra[2,1]', 'Rc[2,1]', 'Re[2,1]') )
Conf3		<- mxCI (c ('RphACE[1,1]', 'RphACE[1,2]', 'RphACE[1,3]') )
AceModel	<- mxModel( "ACE", pars, modelMZ, modelDZ, minus2ll, obj, Conf1, Conf2, Conf3)
# ------------------------------------------------------------------------------

# 3) RUN AceModel
#ACEFit   	<- mxTryHard(AceModel, extraTries = 5, intervals=F)
#AceGFit	<- mxTryHardOrdinal( AceModel, greenOK = TRUE, checkHess = FALSE, finetuneGradient=FALSE, exhaustive=TRUE, OKstatuscodes=c(0,1,5,6), wtgcsv=c("prev"),intervals=T, extraTries=5)
ACEFit	<- mxRun(AceModel, intervals=T)
(ACESum 	<- summary(ACEFit))

# Generate AceModel Output
mxEval(MZ.ExpCovMZ, ACEFit)
mxEval(DZ.ExpCovDZ, ACEFit)
mxEval(ACE.h2, ACEFit)
mxEval(ACE.c2, ACEFit)
mxEval(ACE.e2, ACEFit)
mxEval(ACE.Ra, ACEFit)
mxEval(ACE.Rc, ACEFit)
mxEval(ACE.Re, ACEFit)
mxEval(ACE.Rph, ACEFit)
mxEval(ACE.RphACE, ACEFit)


# 4) Run AE Model for Mental Health Variables -------------

# Matrices to store a, c, and e Path Coefficients
pathA	<- mxMatrix( type="Lower", nrow=nv, ncol=nv, free=TRUE, values=c(1,-.3,.8), labels=c("a11", "a21", "a22"),  name="a" ) 
pathC	<- mxMatrix( type="Lower", nrow=nv, ncol=nv, free=TRUE, values=c(1,-.3,.8), labels=c("c11", "c21", "c22"), name="c" )
pathE	<- mxMatrix( type="Lower", nrow=nv, ncol=nv, free=TRUE, values=c(1,-.3,.8), labels=c("e11", "e21", "e22"), name="e" )

# Matrix for expected Means and Thresholds
Mean	<-mxMatrix( "Full", 1, ntv, free=c(T,F,T,F), values=c(3.7,0,3.7,0), labels=c("m1",NA,"m1",NA), name="ExpMean" )
Tr	<-mxMatrix( "Full", nrow=1, ncol=2, free=T, values=1.6, labels=c("TH","TH"), name="ExpThres") #Original script constrained the lbound and Ubound to -4 and 4 -not sure why

# Matrices generated to hold A, C, and E computed Variance Components
covA	<- mxAlgebra( expression=a %*% t(a), name="A" )
covC	<- mxAlgebra( expression=c %*% t(c), name="C" ) 
covE	<- mxAlgebra( expression=e %*% t(e), name="E" )

# Algebra to compute standardized variance components
covP	<- mxAlgebra( expression=A+C+E, name="V") 
StA	<- mxAlgebra( expression=A/V, name="h2")
StC	<- mxAlgebra( expression=C/V, name="c2")
StE	<- mxAlgebra( expression=E/V, name="e2")

# Algebra to compute Phenotypic, A, C & E correlations
matI	<- mxMatrix( type="Iden", nrow=nv, ncol=nv, name="I")
rph	<- mxAlgebra( expression= solve(sqrt(I*V)) %*% V %*% solve(sqrt(I*V)), name="Rph")
rA	<- mxAlgebra( expression= solve(sqrt(I*A)) %*% A %*% solve(sqrt(I*A)), name="Ra" )
rE	<- mxAlgebra( expression= solve(sqrt(I*E)) %*% E %*% solve(sqrt(I*E)), name="Re" )

#rC	<- mxAlgebra( expression= solve(sqrt(I*C)) %*% C %*% solve(sqrt(I*C)), name="Rc")

# Constraint on total variance of Ordinal variable (A+C+E=1)
varL	<- mxConstraint( expression=V[2,2]==1, name="L" )

# Algebra to compute Rph-A, Rph-C & Rph-E between Havechildbywave26-[Mental Health variable] 
rphace<- mxAlgebra( expression= cbind ((sqrt(h2[1,1])*Ra[2,1]*sqrt(h2[2,2])),  
                                         #(sqrt(c2[1,1])*Rc[2,1]*sqrt(c2[2,2])), 
                                         (sqrt(e2[1,1])*Re[2,1]*sqrt(e2[2,2])) ), name="RphAE" )

# Algebra for expected Variance/Covariance Matrices in MZ & DZ twins
covMZ	<- mxAlgebra( expression= rbind( cbind(A+C+E , A+C),
                                       cbind(A+C  , A+C+E)), name="ExpCovMZ" )
covDZ	<- mxAlgebra( expression= rbind( cbind(A+C+E      , 0.5%x%A+C),
                                       cbind(0.5%x%A+C , A+C+E)), name="ExpCovDZ" )
# Data objects for Multiple Groups
dataMZ   <- mxData( observed=mzData, type="raw" )
dataDZ   <- mxData( observed=dzData, type="raw" )

# Objective objects for Multiple Groups
objMZ	<- mxExpectationNormal( covariance="ExpCovMZ", means="ExpMean", dimnames=selVars, thresholds="ExpThres", threshnames=c("Havechildbywave261","Havechildbywave262")  )
objDZ	<- mxExpectationNormal( covariance="ExpCovDZ", means="ExpMean", dimnames=selVars, thresholds="ExpThres", threshnames=c("Havechildbywave261","Havechildbywave262")  )

fitFunction <- mxFitFunctionML()

# Combine Groups
pars		<- list( pathA, pathC, pathE, covA, covC, covE, covP, StA, StC, StE, matI, rph, rA, rE, rphace, Mean, Tr )
modelMZ	<- mxModel( pars, covMZ, dataMZ, objMZ, fitFunction,varL, name="MZ" )
modelDZ	<- mxModel( pars, covDZ, dataDZ, objDZ, fitFunction, name="DZ" )
minus2ll	<- mxAlgebra( expression=MZ.objective + DZ.objective, name="m2LL" )
obj		<- mxFitFunctionAlgebra( "m2LL" )
Conf1		<- mxCI (c ('h2[1,1]', 'h2[2,2]', 'c2[1,1]', 'c2[2,2]', 'e2[1,1]', 'e2[2,2]') )
Conf2		<- mxCI (c ('Rph[2,1]', 'Ra[2,1]', 'Re[2,1]') )
Conf3		<- mxCI (c ('RphAE[1,1]', 'RphAE[1,2]') ) #RphACE[1,3]
AEModel	<- mxModel( "AE", pars, modelMZ, modelDZ, minus2ll, obj, Conf1, Conf2, Conf3)
# ------------------------------------------------------------------------------

#AEModel		<-mxModel(ACEFit, name="AE")
AEModel		<-omxSetParameters(AEModel, labels=c("c11", "c21"), free=F, values=0 ) 
AEFit		<-mxRun(AEModel, intervals=T) 
(AESum		<-summary (AEFit))
#omxGetParameters(AEModel)


# COMPARE MODELS: Print Comparative Fit Statistics
# Save for Model fit stats
# ---------------------------------------------------------------------------------------------

mxCompare(SatFit, ACEFit)
ACEAEfit <- mxCompare(ACEFit, AEFit)
#AE_Efit  <- mxCompare(AEFit, EFit) No need to run this since none of the univariates are E 

## -----------------------------------------------------------------------

## Compare models: fit statistics
## Note: the [2,1] within the compare command  will suppress the fit of the first model
## (ACE) to be printed for that comparison (to avoid repeats in the output table)
## Compare models: fit statistics
## Note: the [2,1] within the compare command  will suppress the fit of the first model
## (ACE) to be printed for that comparison (to avoid repeats in the output table)
# Compare models: fit statistics
Nested.fit <- rbind(
  mxCompare(ACEFit, AEFit)[2,] # Comparison between ACE and AE
  
)

#Nested.fit2 <- mxCompare(SatFit, ACEFit)

# Perform model comparison
p_value_ACE_AE <- mxCompare(ACEFit, AEFit)[2, "p" ]

#str(p_value_ACE_AE)
#view(mxCompare(ACEFit, EFit))

# Conditional extraction based on p-value
# Conditional extraction based on p-value
if (p_value_ACE_AE > 0.05) {
  # Extract AE model outputs
  current_h21 <- AESum$CI[1, 2]  #Mental health variable 
  current_h22 <- AESum$CI[2, 2]  #Havechildbywave26
  current_c21 <- AESum$CI[3, 2] 
  current_c22 <- AESum$CI[4, 2] 
  current_e21 <- AESum$CI[5, 2] 
  current_e22 <- AESum$CI[6, 2] 
  
  # Confidence intervals for AE model
  # We needed to compute out CIs in the twin model above 
  current_h21.CI.lower <- AESum$CI[1, 1]
  current_h21.CI.upper <- AESum$CI[1, 3]
  current_c21.CI.lower <- AESum$CI[3, 1]
  current_c21.CI.upper <- AESum$CI[3, 3]
  current_e21.CI.lower <- AESum$CI[5, 1]
  current_e21.CI.upper <- AESum$CI[5, 3]
  current_e22.CI.lower <- AESum$CI[6, 1]
  current_e22.CI.upper <- AESum$CI[6, 3]
  current_h22.CI.lower <- AESum$CI[2, 1]
  current_h22.CI.upper <- AESum$CI[2, 3]
  current_c22.CI.lower <- AESum$CI[4, 1]
  current_c22.CI.upper <- AESum$CI[4, 3]
  
  
  # Extract rMZ and rDZ correlations
  current_nMZ <- nrow(mzData)
  current_nDZ <- nrow(dzData)
  
  # Extract Rph, Ra, Rph
  current_Rph <- AESum$CI$estimate[7]
  ACESum$CI$estimate
  current_Rph.CI.lower <- AESum$CI[7, 1]
  current_Rph.CI.upper <- AESum$CI[7, 3]
  current_Ra <- AESum$CI[10, 2]
  current_Ra.CI.lower <- AESum$CI[10, 1]
  current_Ra.CI.upper <-AESum$CI[10, 3]
  current_Rc <- AESum$CI[9, 2]
  current_Rc.CI.lower <- AESum$CI[9, 1]
  current_Rc.CI.upper <-AESum$CI[9, 3]
  current_Re <- AESum$CI[11, 2]
  current_Re.CI.lower <- AESum$CI[11, 1]
  current_Re.CI.upper <-AESum$CI[11, 3]
  
  # AE model does not have c2, so assign NA for shared environment and rc
  current_c2 <- NA
  current_c2.CI.lower <- NA
  current_c2.CI.upper <- NA
  current_Rc <- NA
  current_Rc.CI.lower <- NA
  current_Rc.CI.upper <-NA
  
  #Save model fit indices
  fullAIC <- ACEAEfit$AIC[1]
  fullminus2LL <- ACEAEfit$minus2LL[1]
  fulldf <- ACEAEfit$df[1]
  
  ACEAE_AIC <- ACEAEfit$AIC[2]
  ACEAE_minus2LL <- ACEAEfit$minus2LL[2]
  ACEAE_df <- ACEAEfit$df[2]
  ACEAE_diffLL <- ACEAEfit$diffLL[2]
  ACEAE_p <- ACEAEfit$p[2]
  
  
} else {
  
  # If p-value <= 0.05, extract ACE model outputs
  current_h21 <- ACESum$CI[1, 2] #Mental health variable 
  current_h22 <- ACESum$CI[2, 2] #Havechildbywave26
  current_c21 <- ACESum$CI[3, 2]  
  current_c22 <- ACESum$CI[4, 2] 
  current_e21 <- ACESum$CI[5, 2] 
  current_e22 <- ACESum$CI[6, 2] 
  
  # Confidence intervals for ACE model
  current_h21.CI.lower <- ACESum$CI[1, 1]
  current_h21.CI.upper <- ACESum$CI[1, 3]
  current_c21.CI.lower <- ACESum$CI[3, 1]
  current_c21.CI.upper <- ACESum$CI[3, 3]
  current_e21.CI.lower <- ACESum$CI[5, 1]
  current_e21.CI.upper <- ACESum$CI[5, 3]
  current_e22.CI.lower <- ACESum$CI[6, 1]
  current_e22.CI.upper <- ACESum$CI[6, 3]
  current_h22.CI.lower <- ACESum$CI[2, 1]
  current_h22.CI.upper <- ACESum$CI[2, 3]
  current_c22.CI.lower <- ACESum$CI[4, 1]
  current_c22.CI.upper <- ACESum$CI[4, 3]
  
  # Extract Rph, Ra, Rph
  current_Rph <- ACESum$CI$estimate[7]
  #AESum$CI$estimate
  current_Rph.CI.lower <- ACESum$CI[7, 1]
  current_Rph.CI.upper <- ACESum$CI[7, 3]
  current_Ra <- ACESum$CI[11, 2]
  current_Ra.CI.lower <- ACESum$CI[11, 1]
  current_Ra.CI.upper <-ACESum$CI[11, 3]
  current_Rc <- ACESum$CI[12, 2]
  current_Rc.CI.lower <- ACESum$CI[12, 1]
  current_Rc.CI.upper <-ACESum$CI[12, 3]
  current_Re <- ACESum$CI[13, 2]
  current_Re.CI.lower <- ACESum$CI[13, 1]
  current_Re.CI.upper <-ACESum$CI[13, 3]
  
  # Extract rMZ and rDZ correlations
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

}

# Print the results in the output file
# currentVar is defined somewhere earlier in your script

# Define current variable for results
Biv_cont <- rbind(Biv_cont, data.frame(
  Variable = currentVar, 
  nMZ_pairs = current_nMZ, 
  nDZ_pairs = current_nDZ, 
  rPh = current_Rph, 
  rPh.CI.lower = current_Rph.CI.lower,
  rPh.CI.upper = current_Rph.CI.upper,
  h21 = current_h21, 
  h21.CI.lower = current_h21.CI.lower, 
  h21.CI.upper = current_h21.CI.upper,
  c21 = current_c21, 
  c21.CI.lower = current_c21.CI.lower, 
  c21.CI.upper = current_c21.CI.upper,
  e21 = current_e21, 
  e21.CI.lower = current_e21.CI.lower, 
  e21.CI.upper = current_e21.CI.upper,
  h22 = current_h22,
  h22.CI.lower = current_h22.CI.lower, 
  h22.CI.upper = current_h22.CI.upper,
  c22 = current_c22,
  c22.CI.lower = current_c22.CI.lower, 
  c22.CI.upper = current_c22.CI.upper,
  e22 = current_e22,
  e22.CI.lower = current_e22.CI.lower, 
  e22.CI.upper = current_e22.CI.upper, 
  Ra = current_Ra,
  Ra.CI.lower = current_Ra.CI.lower,
  Ra.CI.upper = current_Ra.CI.upper,
  Rc = current_Rc,
  Rc.CI.lower = current_Rc.CI.lower,
  Rc.CI.upper = current_Rc.CI.upper,
  Re = current_Re,
  Re.CI.lower = current_Re.CI.lower,
  Re.CI.upper = current_Re.CI.upper
))

# Append the current model fit statistics to the `modelfits` data frame
modelfits <- rbind(modelfits, data.frame(
  Variable = currentVar,
  Model = c("Full", "ACEAE"),
  AIC = c(fullAIC, ACEAE_AIC),
  Minus2LL = c(fullminus2LL, ACEAE_minus2LL),
  DF = c(fulldf, ACEAE_df),
  DiffLL = c(NA, ACEAE_diffLL),  # NA for "Full" model, no DiffLL for it
  P_value = c(NA, ACEAE_p)  # NA for "Full" model, no p-value for it
))

#print(currentVar)  # Check that `currentVar` is updating each time
print(Biv_cont)    # See how `Biv_cont` updates with each loop

# Saving model fit results into a .txt file
# Open the sink (i.e., start writing to a file)
sink(paste(outFileStem, currentVar, ".txt", sep = ""), append = TRUE)


cat("\n\nMODEL FITTING: Bivariate Saturated\n\n")
print(SatSum)

cat("\n\nMODEL FITTING: Bivariate ACE\n\n")
print(ACESum)

cat("\n\nMODEL FITTING: Bivariate AE\n\n")
print(AESum)

cat("\nMODEL FITTING: Bivariate comparative fit statistics\n(ACE/AE )\n\n")
print(
  rbind(
    mxCompare(ACEFit, AEFit)[2,]
  ))

cat("\nMODEL FITTING: Bivariate comparative fit statistics\n(saturated/ACE)\n\n")
print(mxCompare(SatFit, ACEFit))

#write.csv(Nested.fit2, paste(outFileStem, currentVar, "_nested_fit_2.csv", sep="")) 

# Close the sink (i.e., stop writing to the file)
sink()

# (Some p values from the submodel comparison are very small. Consider making them
# human-readable with something like: lapply(valuesList, round, digits=3).)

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
variables <- c("rPh", "h21", "c21", "e21", "h22", "c22", "e22", "Ra", "Rc", "Re")

# Loop through each variable and create the CI column
for (var in variables) {
  # Dynamically generate the CI column names and apply the combine_CI function
  Biv_cont[[paste0(var, "_CI")]] <- combine_CI(Biv_cont[[var]], 
                                               Biv_cont[[paste0(var, ".CI.lower")]], 
                                               Biv_cont[[paste0(var, ".CI.upper")]])
}

# Check the resulting data frame
head(Biv_cont)

# Save the results ####
write.csv(Biv_cont, paste(outFileStem, "BivACE_cont-ord_250826_merged.csv", sep=""), row.names = FALSE)
write.xlsx(modelfits, paste(outFileStem, "BivACEcont_modelfit_250826_binary.xlsx", sep=""))

 #Reset all active sinks
while (sink.number() > 0) {
 sink()  # Close each active sink
}

closeAllConnections()









