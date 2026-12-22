import scipy.stats as st
from einops import rearrange
from scipy.stats import qmc
import random
import numpy as np
import os
from file_paths_and_consts import *

# d should be equal to length of the number of parameters
# n depends on how many samples we want to generate per scenario, it can change across scenarios, but not across params
def sampling(seed=0,dimension=2,num_samples=5,technique='LHC'):
    random.seed(42)
    np.random.seed(42)
    if technique=='LHC':
        all_sampler = qmc.LatinHypercube(d=dimension,seed=seed)
        samples = all_sampler.random(n=num_samples) 
        reshaped_sample = rearrange(samples,'n d -> d n')
        return reshaped_sample
    if technique=='MC':
        cur_sample = np.random.rand(d,n)
        return cur_sample
    else:
        raise NotImplementedError
    ##final output is a numpy array of shape D X N, D is the param dimension, N is the number of samples

def distribution_mapping(dist_params,samples,dist_type="uniform"):
    if dist_type=='uniform': #assume order: min, max
        min_val = dist_params[0] # loc is the min values
        scale_val = dist_params[1]-dist_params[0] # scale is max value minus min value 
        mapped_samples = st.uniform(loc=min_val,scale=scale_val).ppf(samples)
    elif dist_type=='normal': #assume order: mean, stdev
        mean_val = dist_params[0] # loc is the mean
        stdev_val = dist_params[1] # scale is the standard deviation
        mapped_samples = st.norm(loc=mean_val,scale=stdev_val).ppf(samples)
    elif dist_type=='gamma':
        loc_val = dist_params[0] #
        scale_val = dist_params[1] # scale is 1/beta
        a_val = dist_params[2] # a is the shape parameter for gamma dist
        mapped_samples = st.gamma(loc=loc_val,scale=scale_val,a=a_val).ppf(samples)
    elif dist_type=='triangular': #assume order is min, mode, max
        min_val = dist_params[0] # loc is minimum value
        scale_val = dist_params[2] - dist_params[0] # scale is max value minus min value
        c_val = (dist_params[1]-dist_params[0])/(dist_params[2]-dist_params[0]) # c shape parameter
        mapped_samples = st.triang(loc=min_val,scale=scale_val,c=c_val).ppf(samples)
    elif dist_type=='lognormal': #assume order is mean, stdev of the lognormal dist. Need to get mean/stdev of underlying normal
        mu_norm = np.log(dist_params[0]**2/np.sqrt(dist_params[0]**2 + dist_params[1]**2)) #mean of normal dist 
        sd_norm = np.sqrt(np.log(1+(dist_params[1]**2/dist_params[0]**2))) #standard deviation of normal distribution
        s_val = sd_norm
        scale_val = np.exp(mu_norm)
        mapped_samples = st.lognorm(s=s_val,scale=scale_val).ppf(samples)
    elif dist_type=='beta': #assume order is alpha, beta, min, max
        alpha_val = dist_params[0]
        beta_val = dist_params[1]
        loc_val = dist_params[2] #loc is min
        scale_val = dist_params[3] - dist_params[2] #scale is max minus min
        mapped_samples = st.beta(a=alpha_val,b=beta_val,loc=loc_val,scale=scale_val).ppf(samples)
    else:
        raise NotImplementedError
    return mapped_samples


def save_sampled_csvs(attr,attr_df,scene_name,samples):
    for sample_idx, sample in enumerate(samples):
        attr_df[REQ_YEARS] = sample
        filename = attr_save_dir[attr]+attr_file_prefix[attr]+'_'+scene_name+'_sample_'+str(sample_idx)+'.csv'
        #print('saving a file with ',sample,'as',attr,'with name suffix scene:',scene_name,'and sample',sample_idx,'in',filename)
        if not os.path.isdir(attr_save_dir[attr]):
            print('creating directory for storing csv for',attr)
            os.makedirs(attr_save_dir[attr])
        attr_df.to_csv(filename,index=False)


    
