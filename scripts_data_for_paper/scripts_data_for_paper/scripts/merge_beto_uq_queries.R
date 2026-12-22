# ..............................................................................
# set paths --------------------------------------------------------------------
# ..............................................................................
DIR <- '/rcfs/projects/beto_uq/ensemble_generation/ensemble_sonly_20260821/queries/query_results_temp/'
DIR2 <- '/rcfs/projects/beto_uq/ensemble_generation/ensemble_sonly_20260821/queries/query_results/'
#after each project file has been created, get a list of all of them
#get list of individual project files
prj_files <- list.files(DIR)

merged_prj <- list()

#now add for loop, that goes through the prj_files and LOADS each one.
for (prj in prj_files) {
  merged_prj <- append(merged_prj,rgcam::loadProject(paste0(DIR,prj)))
  #file.remove(paste0(DIR,prj))
}

#save merged project
rgcam::saveProject(merged_prj,paste0(DIR2,'ensemble_sonly_20260821.dat'))

  
