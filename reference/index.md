# Package index

## Data Preparation

Functions for formatting and preparing test data

- [`dataFormat()`](https://kosugitti.github.io/exametrika/reference/dataFormat.md)
  : dataFormat
- [`longdataFormat()`](https://kosugitti.github.io/exametrika/reference/longdataFormat.md)
  : Long Format Data Conversion

## Descriptive Statistics

Item-level and test-level descriptive statistics

- [`TestStatistics()`](https://kosugitti.github.io/exametrika/reference/TestStatistics.md)
  : Simple Test Statistics
- [`ItemStatistics()`](https://kosugitti.github.io/exametrika/reference/ItemStatistics.md)
  : Simple Item Statistics
- [`ItemReport()`](https://kosugitti.github.io/exametrika/reference/ItemReport.md)
  : Generate Item Report for Non-Binary Test Data
- [`ScoreReport()`](https://kosugitti.github.io/exametrika/reference/ScoreReport.md)
  : Generate Score Report for Non-Binary Test Data
- [`StudentAnalysis()`](https://kosugitti.github.io/exametrika/reference/StudentAnalysis.md)
  : StudentAnalysis

## Classical Test Theory

CTT reliability and item analysis

- [`CTT()`](https://kosugitti.github.io/exametrika/reference/CTT.md) :
  Classical Test Theory
- [`AlphaCoefficient()`](https://kosugitti.github.io/exametrika/reference/AlphaCoefficient.md)
  : Alpha Coefficient
- [`OmegaCoefficient()`](https://kosugitti.github.io/exametrika/reference/OmegaCoefficient.md)
  : Omega Coefficient
- [`Dimensionality()`](https://kosugitti.github.io/exametrika/reference/Dimensionality.md)
  : Dimensionality

## Scale Diagnostics

Unidimensionality and monotonicity checks (Mokken-type scalability), and
the order of the ranks after a fit

- [`Scalability()`](https://kosugitti.github.io/exametrika/reference/Scalability.md)
  : Scalability Coefficients (Loevinger's H)
- [`ManifestMonotonicity()`](https://kosugitti.github.io/exametrika/reference/ManifestMonotonicity.md)
  : Manifest Monotonicity (Rest-Score Regression)
- [`MonotonicityCheck()`](https://kosugitti.github.io/exametrika/reference/MonotonicityCheck.md)
  : Check Unidimensionality and Monotonicity Before an Ordered Analysis
- [`OrderCheck()`](https://kosugitti.github.io/exametrika/reference/OrderCheck.md)
  : Check the Stochastic Order of the Ranks in an Ordinal Biclustering

## Item Analysis

Item-level analysis functions

- [`ItemTotalCorr()`](https://kosugitti.github.io/exametrika/reference/ItemTotalCorr.md)
  : Item-Total Correlation
- [`ItemEntropy()`](https://kosugitti.github.io/exametrika/reference/ItemEntropy.md)
  : Item Entropy
- [`ItemThreshold()`](https://kosugitti.github.io/exametrika/reference/ItemThreshold.md)
  : Item Threshold
- [`ItemLift()`](https://kosugitti.github.io/exametrika/reference/ItemLift.md)
  : Item Lift
- [`ItemOdds()`](https://kosugitti.github.io/exametrika/reference/ItemOdds.md)
  : Item Odds
- [`ITBiserial()`](https://kosugitti.github.io/exametrika/reference/ITBiserial.md)
  : Item-Total Biserial Correlation
- [`InterItemAnalysis()`](https://kosugitti.github.io/exametrika/reference/InterItemAnalysis.md)
  : Inter-Item Analysis for Psychometric Data

## Test-level Analysis

Test-level fit and response functions

- [`TestResponseFunc()`](https://kosugitti.github.io/exametrika/reference/TestResponseFunc.md)
  : TRF for IRT
- [`TestInformationFunc()`](https://kosugitti.github.io/exametrika/reference/TestInformationFunc.md)
  : TIF for IRT

## Correlation Measures

Correlation and association measures

- [`BiserialCorrelation()`](https://kosugitti.github.io/exametrika/reference/BiserialCorrelation.md)
  : Biserial Correlation
- [`TetrachoricCorrelationMatrix()`](https://kosugitti.github.io/exametrika/reference/TetrachoricCorrelationMatrix.md)
  : Tetrachoric Correlation Matrix
- [`PolychoricCorrelationMatrix()`](https://kosugitti.github.io/exametrika/reference/PolychoricCorrelationMatrix.md)
  : Polychoric Correlation Matrix
- [`PhiCoefficient()`](https://kosugitti.github.io/exametrika/reference/PhiCoefficient.md)
  : Phi-Coefficient
- [`MutualInformation()`](https://kosugitti.github.io/exametrika/reference/MutualInformation.md)
  : Mutual Information
- [`tetrachoric()`](https://kosugitti.github.io/exametrika/reference/tetrachoric.md)
  : Tetrachoric Correlation
- [`polychoric()`](https://kosugitti.github.io/exametrika/reference/polychoric.md)
  : Polychoric Correlation
- [`polyserial()`](https://kosugitti.github.io/exametrika/reference/polyserial.md)
  : Polyserial Correlation
- [`chatterjee_xi()`](https://kosugitti.github.io/exametrika/reference/chatterjee_xi.md)
  : Chatterjee's xi correlation coefficient
- [`xi_stable()`](https://kosugitti.github.io/exametrika/reference/xi_stable.md)
  : Bootstrap-averaged Chatterjee's xi
- [`chatterjee_matrix()`](https://kosugitti.github.io/exametrika/reference/chatterjee_matrix.md)
  : Pairwise Chatterjee's xi correlation matrix

## Graphical Models

Sparse precision matrix estimation

- [`Glasso()`](https://kosugitti.github.io/exametrika/reference/Glasso.md)
  : Graphical Lasso for Gaussian Graphical Models

## Item Response Theory

IRT models for binary and polytomous data

- [`IRT()`](https://kosugitti.github.io/exametrika/reference/IRT.md) :
  Estimating Item parameters using EM algorithm
- [`GRM()`](https://kosugitti.github.io/exametrika/reference/GRM.md) :
  Graded Response Model (GRM)
- [`LogisticModel()`](https://kosugitti.github.io/exametrika/reference/LogisticModel.md)
  : Four-Parameter Logistic Model
- [`ItemInformationFunc()`](https://kosugitti.github.io/exametrika/reference/ItemInformationFunc.md)
  : IIF for 4PLM
- [`grm_prob()`](https://kosugitti.github.io/exametrika/reference/grm_prob.md)
  : Probability function for GRM
- [`grm_iif()`](https://kosugitti.github.io/exametrika/reference/grm_iif.md)
  : Item Information Function for GRM

## Latent Class / Rank Analysis

LCA and LRA for classification of examinees

- [`LCA()`](https://kosugitti.github.io/exametrika/reference/LCA.md) :
  Latent Class Analysis
- [`LRA()`](https://kosugitti.github.io/exametrika/reference/LRA.md) :
  Latent Rank Analysis

## Biclustering

Simultaneous clustering of items and examinees

- [`Biclustering()`](https://kosugitti.github.io/exametrika/reference/Biclustering.md)
  : Biclustering and Ranklustering Analysis
- [`Biclustering_IRM()`](https://kosugitti.github.io/exametrika/reference/Biclustering_IRM.md)
  : Biclustering with Infinite Relational Model
- [`GridSearch()`](https://kosugitti.github.io/exametrika/reference/GridSearch.md)
  : Grid Search for Optimal Parameters
- [`DistractorAnalysis()`](https://kosugitti.github.io/exametrika/reference/DistractorAnalysis.md)
  [`print(`*`<DistractorAnalysis>`*`)`](https://kosugitti.github.io/exametrika/reference/DistractorAnalysis.md)
  [`plot(`*`<DistractorAnalysis>`*`)`](https://kosugitti.github.io/exametrika/reference/DistractorAnalysis.md)
  : Distractor Analysis

## Bayesian Network Models

Network models and structure learning

- [`BNM()`](https://kosugitti.github.io/exametrika/reference/BNM.md) :
  Bayesian Network Model
- [`BNM_exact()`](https://kosugitti.github.io/exametrika/reference/BNM_exact.md)
  : Exact Structure Learning for BNM under an Item Order
- [`BNM_GA()`](https://kosugitti.github.io/exametrika/reference/BNM_GA.md)
  : Structure Learning for BNM by simple GA
- [`BNM_PBIL()`](https://kosugitti.github.io/exametrika/reference/BNM_PBIL.md)
  : Structure Learning for BNM by PBIL

## Local Dependence Models

Models combining latent structure with item dependencies

- [`LDLRA()`](https://kosugitti.github.io/exametrika/reference/LDLRA.md)
  : Local Dependence Latent Rank Analysis
- [`LDLRA_PBIL()`](https://kosugitti.github.io/exametrika/reference/LDLRA_PBIL.md)
  : Structure Learning for LDLRA by PBIL algorithm
- [`LDB()`](https://kosugitti.github.io/exametrika/reference/LDB.md) :
  Local Dependence Biclustering
- [`BINET()`](https://kosugitti.github.io/exametrika/reference/BINET.md)
  : Bicluster Network Model

## Scoring Functions

Scoring and scaling functions

- [`crr()`](https://kosugitti.github.io/exametrika/reference/crr.md) :
  Correct Response Rate
- [`nrs()`](https://kosugitti.github.io/exametrika/reference/nrs.md) :
  Number Right Score
- [`passage()`](https://kosugitti.github.io/exametrika/reference/passage.md)
  : Passage Rate of Student
- [`percentile()`](https://kosugitti.github.io/exametrika/reference/percentile.md)
  : Student Percentile Ranks
- [`sscore()`](https://kosugitti.github.io/exametrika/reference/sscore.md)
  : Standardized Score
- [`stanine()`](https://kosugitti.github.io/exametrika/reference/stanine.md)
  : Stanine Scores
- [`CSR()`](https://kosugitti.github.io/exametrika/reference/CSR.md) :
  Conditional Selection Rate
- [`JSR()`](https://kosugitti.github.io/exametrika/reference/JSR.md) :
  Joint Selection Rate
- [`CCRR()`](https://kosugitti.github.io/exametrika/reference/CCRR.md) :
  Conditional Correct Response Rate
- [`JCRR()`](https://kosugitti.github.io/exametrika/reference/JCRR.md) :
  Joint Correct Response Rate
- [`JointSampleSize()`](https://kosugitti.github.io/exametrika/reference/JointSampleSize.md)
  : Joint Sample Size

## Model Fit

Model fit index computation

- [`M2()`](https://kosugitti.github.io/exametrika/reference/M2.md) :
  Limited-information goodness-of-fit statistic (M2)
- [`add_M2()`](https://kosugitti.github.io/exametrika/reference/add_M2.md)
  : Attach the margin-based fit indices to a fitted model

## S3 Methods

Plot, print and predict methods for exametrika objects

- [`plot(`*`<exametrika>`*`)`](https://kosugitti.github.io/exametrika/reference/plot.exametrika.md)
  : Plot Method for Objects of Class "exametrika"
- [`print(`*`<exametrika>`*`)`](https://kosugitti.github.io/exametrika/reference/print.exametrika.md)
  : Print Method for Exametrika Objects
- [`predict(`*`<exametrika>`*`)`](https://kosugitti.github.io/exametrika/reference/predict.exametrika.md)
  : Classify new respondents with a fitted model
- [`equate()`](https://kosugitti.github.io/exametrika/reference/equate.md)
  : Equate new items and respondents to a fitted model
- [`as_biclustering()`](https://kosugitti.github.io/exametrika/reference/as_biclustering.md)
  : Build a biclustering reference from published field profiles

## Internal

Internal helper functions (not intended for direct use)

- [`calcFitIndices()`](https://kosugitti.github.io/exametrika/reference/calcFitIndices.md)
  : calc Fit Indices
- [`TestFit()`](https://kosugitti.github.io/exametrika/reference/TestFit.md)
  : Model Fit Functions for test whole
- [`ItemFit()`](https://kosugitti.github.io/exametrika/reference/ItemFit.md)
  : Model Fit Functions for Items
- [`TestFitSaturated()`](https://kosugitti.github.io/exametrika/reference/TestFitSaturated.md)
  : Model Fit Functions for saturated model
- [`RaschModel()`](https://kosugitti.github.io/exametrika/reference/RaschModel.md)
  : Rasch Model
- [`TwoPLM()`](https://kosugitti.github.io/exametrika/reference/TwoPLM.md)
  : Two-Parameter Logistic Model
- [`ThreePLM()`](https://kosugitti.github.io/exametrika/reference/ThreePLM.md)
  : Three-Parameter Logistic Model
- [`IIF2PLM()`](https://kosugitti.github.io/exametrika/reference/IIF2PLM.md)
  : IIF for 2PLM
- [`IIF3PLM()`](https://kosugitti.github.io/exametrika/reference/IIF3PLM.md)
  : IIF for 3PLM
- [`AlphaIfDel()`](https://kosugitti.github.io/exametrika/reference/AlphaIfDel.md)
  : Alpha Coefficient if Item removed
- [`BitRespPtn()`](https://kosugitti.github.io/exametrika/reference/BitRespPtn.md)
  : Binary pattern maker
- [`LD_param_est()`](https://kosugitti.github.io/exametrika/reference/LD_param_est.md)
  : LDparam set
- [`PSD_item_params()`](https://kosugitti.github.io/exametrika/reference/PSD_item_params.md)
  : internal functions for PSD of Item parameters
- [`asymprior()`](https://kosugitti.github.io/exametrika/reference/asymprior.md)
  : Prior distribution function with guessing parameter
- [`maxParents_penalty()`](https://kosugitti.github.io/exametrika/reference/maxParents_penalty.md)
  : Utility function for searching DAG
- [`objective_function_IRT()`](https://kosugitti.github.io/exametrika/reference/objective_function_IRT.md)
  : Log-likelihood function used in the Maximization Step (M-Step).
- [`slopeprior()`](https://kosugitti.github.io/exametrika/reference/slopeprior.md)
  : Prior distribution function with respect to the slope.
- [`softmax()`](https://kosugitti.github.io/exametrika/reference/softmax.md)
  : softmax function

## Sample Datasets

Included datasets for examples and testing

- [`J5S10`](https://kosugitti.github.io/exametrika/reference/J5S10.md) :
  J5S10
- [`J5S1000`](https://kosugitti.github.io/exametrika/reference/J5S1000.md)
  : J5S1000
- [`J12S5000`](https://kosugitti.github.io/exametrika/reference/J12S5000.md)
  : J12S5000
- [`J15S500`](https://kosugitti.github.io/exametrika/reference/J15S500.md)
  : J15S500
- [`J15S3810`](https://kosugitti.github.io/exametrika/reference/J15S3810.md)
  : J15S3810
- [`J20S400`](https://kosugitti.github.io/exametrika/reference/J20S400.md)
  : J20S400
- [`J20S600`](https://kosugitti.github.io/exametrika/reference/J20S600.md)
  : J20S600
- [`J35S500`](https://kosugitti.github.io/exametrika/reference/J35S500.md)
  : J35S500
- [`J35S515`](https://kosugitti.github.io/exametrika/reference/J35S515.md)
  : J35S515
- [`J21S300`](https://kosugitti.github.io/exametrika/reference/J21S300.md)
  : J21S300
- [`J35S5000`](https://kosugitti.github.io/exametrika/reference/J35S5000.md)
  : J35S5000
- [`J50S100`](https://kosugitti.github.io/exametrika/reference/J50S100.md)
  : J50S100
