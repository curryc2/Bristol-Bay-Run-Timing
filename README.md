# Bristol-Bay-Run-Timing
## figs
Directory for produced figures.

***
Description of Files

Name                                    | Description
----------------------------------------|--------------------------------
Data:  This folder holds all of the raw data and the files to process that data, as well as files that pull data from online sources.  This code is all accessed through the code used to run the stan models

Output:  This folder holds saved RDS files from all of the fitted stan models

R:  This folder holds all model fitting code that is not a part of the stan model fitting.  Primarily, this includes the BAS and LM model fitting that was used for modeling median run timing.  Additionally, Pull data scripts are provided here for consolidating all data needed for model fitting processes.

Stan:  This folder contains all of the code needed to fit Stan models for lag time analyses, as well as the code needed to visualize model results
	Specifically, v1-v4 are preliminary models that lead to the development of v-5, the final baywide model fitting lag time without environmental covariates.  This was followed by v6 and v6-2, which use environmental covariates and are fit for each year, and v7 which fits these as an overarching process with interannual variability.  In these models, the covariates are averaged over the Port Moller days and are:  1=sst, 2=eastwind, 3=northwind, 4=freshwater discharge.  In the case of v6-2, 4=proportion of ocean 2 age, and 5=freshwater discharge.  In addition to these baywide models, there is also a district specific model (district-v1), which estimates lag times for each individual district.  

Figs:  This folder contains folders with summary figures for each of the fit models, in addition to some other summary graphics created throughout the project.  



