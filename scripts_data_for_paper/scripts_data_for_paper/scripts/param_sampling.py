#File created by: Zakaria LastName, Abigail Birnbaum, Taryn Waite
#Last Updated: 06/17/2025
#param_sampling.py

# This python script is the first in the pipeline to produce GCAM scenarios to run for a bioenergy-focused uncertainty characterization.
# This script samples relevant uncertainties and produces the CSV files for the scenarios that will be run.
# Before running this script, check out the README and make sure you've modified file_paths_and_consts.py appropriately.
# To run the full pipeline, run the commands in the run_generation_pipeline shell script.


#Import Packages
import os #functions related to operating system
import pandas as pd #dataframe analysis
import random #for setting random seed (reproducability)
import numpy as np
import itertools #creating iterators 
#specific files for this project
import sampling_utils #functions for sampling paramter values
from file_paths_and_consts import * #python script with relevant constants and file paths to use for ensemble

#create list of scenario names based on discrete factors
scenario_list= []
discrete_factors_names = list(discrete_factors_dict.keys())
stor_factor_names = list(itertools.product(*list(discrete_factors_dict.values())))
for i in range(len(stor_factor_names)):
    scenario_list.append('_'.join(stor_factor_names[i])) #string format

#create empty dataframe to store all scenarios
stor_samples_params = pd.DataFrame()

for j in range(len(scenario_list)): #loop through scenarios
    scen = scenario_list[j] #get scenario name
    dimension = len(cont_factors_list) #how many continuous dimensions there are to be sampled?
    stor_samples_params_scen = pd.DataFrame() #create empty dataframe to store sampled values for this scenario

    #get "long" name for scenario
    scen_split = scen.split('_') #split using underscore - make sure none of the factors have this in their names
    n_discrete_factors = len(discrete_factors_names)
    scen_long_name = ''
    for f in range(n_discrete_factors):
        scen_long_name = scen_long_name+discrete_factors_names[f]+'_'+scen_split[f]+'_'
    scen_long_name = scen_long_name[:-1]

    #sample random values between 0 and 1 using specified dimension, num_samples, and technique
    reshaped_sample = sampling_utils.sampling(seed=j,dimension=dimension,num_samples=num_samples,technique=technique) #result is numpy array with shape dimension x num_samples

    for i in range(len(cont_factors_list)): #now loop through each continuous factor for that scenario        
        factor = cont_factors_list[i] #get factor 

        dist_type = cont_factors_dict[factor][0] # what is distribution type for that factor?
        params = cont_factors_dict[factor][1] #what are the parameters of that distribution?
        
        cur_samples = sampling_utils.distribution_mapping(params,reshaped_sample[i,:],dist_type=dist_type) #sample from provided distribution
       
        stor_samples_params_scen[factor] = cur_samples #add column with sampled values for this factor

        #create dataframe for scenario + factor combo
        dfi = pd.read_csv(cont_factor_init_tbl[factor]+'.csv') # start by creating an initial dataframe

        # get column names for filtering below
        columns = list(dfi.columns)
        
        save_dir_factor = CSV_SAVE_DIR+factor+'/' #directory to save CSVs
        
        if not os.path.isdir(save_dir_factor): #if directory doesn't exist, create
            os.makedirs(save_dir_factor)
        
        #now loop through number of samples
        for n in range(num_samples): #for each sample
            dfi[str(cont_factors_dict[factor][2])] = cur_samples[n] #populate factor column with sample values
            dfi = dfi.filter(columns) #ensure that we're in the correct order
            #save dataframe as CSV
            filename = save_dir_factor+scen_long_name+'_'+factor+'_sample_'+str(n+1)+'.csv'
            dfi.to_csv(filename,index=False)

    #Generate factors for continous factors that share exact distributions/values with already defined continous factors
    cont_joint_factors = cont_factors_joint_vary_list
    for i in range(len(cont_joint_factors)):
        factor = cont_joint_factors[i] #get factor
        factor_match = cont_factors_joint_vary_dict[factor]
        factor_match_sampled_values = stor_samples_params_scen[factor_match].to_numpy() #get sampled values for the matched factor
        stor_samples_params_scen[factor] = factor_match_sampled_values 
        
        dfi = pd.read_csv(cont_factor_init_tbl[factor]+'.csv') # start by creating an initial datafram]
        columns = list(dfi.columns) #get column names for filtering below
        
        save_dir_factor = CSV_SAVE_DIR+factor+'/' #directory to save CSVs
        if not os.path.isdir(save_dir_factor): #if directory doesn't exist, create
            os.makedirs(save_dir_factor)
        
        for n in range(num_samples): #for each sample
            dfi[str(cont_factors_dict[factor_match][2])] = factor_match_sampled_values[n] #popoulate factor column with sample value from match factor
            dfi = dfi.filter(columns) #ensure columns are in correct order
            #save dataframe as CSV
            filename = save_dir_factor+scen_long_name+'_'+factor+'_sample_'+str(n+1)+'.csv'
            dfi.to_csv(filename,index=False)

    #add discrete factors as columns
    scen_split = scen.split('_')
    for i in range(len(discrete_factors_names)):
        factor = discrete_factors_names[i]
        stor_samples_params_scen[factor] = scen_split[i]
    
    #add scenario name to output CSV that lists sampled parameter values
    stor_samples_params_scen['sample_num'] = list(np.linspace(1,num_samples,num_samples).astype(int).astype(str))
    stor_samples_params_scen['scenario'] = scen_long_name+'_sample_'+stor_samples_params_scen['sample_num']
    stor_samples_params = pd.concat([stor_samples_params,stor_samples_params_scen])
    
stor_samples_params.to_csv(sampled_factors_csv_name,index=False) #save parameter sampling output as CSV