args = base::commandArgs(trailingOnly=TRUE)

# ..............................................................................
# set paths --------------------------------------------------------------------
# ..............................................................................
db_path <- '/rcfs/projects/beto_uq/ensemble_generation/ensemble_sonly_20260821/gcam_output/databases/'
db_list <- list.dirs(db_path,recursive=FALSE, full.names = F)
prj_name <- 'ensemble_sonly_20260821'
queryfile_name <- 'beto_uq_queries.xml'

#make a directory to store query results
DIR <- '/rcfs/projects/beto_uq/ensemble_generation/ensemble_sonly_20260821/queries/query_results_temp/'
dir.create(DIR, showWarnings = FALSE)

# ..............................................................................
# read database  ---------------------------------------------------------------
# ..............................................................................
db_name <- db_list[as.numeric(args[1])][[1]]
conn <- rgcam::localDBConn(db_path, db_name)
prj <- rgcam::addScenario(conn, paste0('query_results_temp/',prj_name,'_',db_name,'.dat'),queryFile = queryfile_name, clobber = T)
  
