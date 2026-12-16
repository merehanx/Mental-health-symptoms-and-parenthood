MENTAL HEALTH SYMPTOMS AND PARENTHOOD:
QUASI-CAUSAL EVIDENCE FROM TWO GENERATIONS
==========================================

Analysis code by Meredith Han


ABOUT
-----
R scripts examining how emotional and conduct symptoms relate to entering
parenthood, using twin data from the Twins Early Development Study (TEDS)
and the Children of TEDS (CoTEDS).

The scripts cover:
  - Trajectories of emotional and conduct symptoms across development
  - Whether these trajectories predict entering parenthood
  - Genetic and environmental influences (twin ACE models)
  - Mental health after entering parenthood, using between-individual,
    within-individual and co-twin control designs


DATA
----
No data are included in this repository. The data contain individual-level
participant information and cannot be shared here. Access must be requested
from the TEDS research team.


SCRIPTS (run in this order)
---------------------------
1.  Earlyparenthood-createdataset
      Cleans the data, defines parenthood status and age at first birth, and
      separates mental health scores from before and after the first birth.
      Creates: Earlyparenthood-cleaned.csv

2.  Earlyparenthood-Mentalvariabledescriptives
      Sample characteristics and descriptive statistics.

3.  LGCM
      Latent growth curve models of emotional and conduct symptoms. Saves each
      person's intercept and slope.
      Creates: Earlyparenthood-LGCMscoresv4_240826.csv

4a. LGCM-T-test-plots
      Correlations, scatterplots and t-tests of the intercepts and slopes.

4b. LGCM-Multivariatecox
      Cox proportional hazards models of time to first birth, with the
      intercept and slope entered together. Standard errors are clustered by
      family.

5.  Univariate-ACE-Binaryvar
      Univariate twin model for parenthood status.

5.  Univariate-ACE-continuousvars
      Univariate twin models for the intercepts and slopes.

5b. Univariate-ACE-graph
      Plots the univariate estimates.

6.  BivACE-Cont-Ord-loop
      Bivariate twin models of parenthood status with each intercept and slope.

6b. Bivariate-ACE-graph
      Plots the bivariate estimates.

7b. PostnatalMentalHealth_Analysis
      Mental health after entering parenthood:
        - Between individuals: parents vs non-parents at age 26
        - Within individuals: last score before vs first score after the birth
        - Co-twin control: pairs where only one twin has a child
        - Contextual and individual factors linked to post-birth symptoms


BEFORE RUNNING
--------------
1. Change the file paths. Scripts use setwd() and full paths from the author's
   computer, for both input and output files.
2. Create a folder called "Datasets" inside the working directory.
3. Scripts 1 and 3 save their CSV files to the working directory, but later
   scripts read them from "Datasets". Move each file there before continuing.
4. Script 5b reads a combined file of univariate estimates
   (uni_ACE_cont_combined_250826.csv), which is not saved under that name by
   the script 5 files.


KEY VARIABLES
-------------
Havechildbywave26     1 = has a child, 0 = no child
                      (-90 and -99 = unsure, treated as missing)
                      Includes people whose first child was born after they
                      completed the age 26 questionnaire.
ageatfirstbirth       Age at first birth. Taken from CoTEDS where recorded,
                      otherwise estimated from questionnaire reports.
..._dropped           Scores collected after the first birth, or in the 10
                      months before it.
randomfamid           Family ID, used to account for twins in the same family.
Y4 to Y26             Age at assessment.
SDQ                   Strengths and Difficulties Questionnaire.
p / t / c in names    Parent, teacher or self (child) report.


SOFTWARE
--------
R, with these packages:
  Data:      tidyverse, dplyr, tidyr, reshape2, foreign, openxlsx
  Models:    OpenMx, lavaan, lmerTest, survival, sandwich, lmtest, MASS, ltm
  Results:   broom.mixed, effectsize, parameters, tableone, psych, Hmisc,
             e1071, pwr, mvtnorm
  Plots:     ggplot2, survminer, corrplot, paletteer


CREDITS
-------
The twin model scripts are adapted from code by Yujing Lin (script 5, binary)
and from twin modelling summer school materials, including bivariate model
notes by Fruhling Rijsdijk (script 6).
