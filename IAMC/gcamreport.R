library(gcamreport)   # o devtools::load_all(".", reset = TRUE) si lo tienes clonado
library(rgcam)

dbpath  <- "C:/GCAM/Nacho/outputs_gcam"          # carpeta que contiene la BD
dbname  <- "hindcasting"        # nombre de la BD
prjname <- "hindcasting.dat"
scen    <- c("BaseYear2015_policy_test_noEEAtradetax")            # tus escenarios
GCAMv   <- "vEurope8.7"              # o "vEurope7.2"

generate_report(db_path = dbpath, db_name = dbname, prj_name = prjname,
                scenarios = scen, GCAM_version = GCAMv,
                final_year = 2050, launch_ui = FALSE)

prj1 <- loadProject(proj = "C:/GCAM/Nacho/outputs_gca/hindcasting_hindcasting.dat")


prj <- rgcam::addMIBatchCSV(fn = "/ruta/queries_manual.csv",
                            proj = prjname,       # el .dat del paso 1
                            clobber = TRUE, saveProj = TRUE)
