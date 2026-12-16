# Start R with --vanilla and run from the package root.
sandbox_lib <- tempfile("CoAirSensor-lib-")
installer_lib <- tempfile("CoAirSensor-installer-")
dir.create(sandbox_lib)
dir.create(installer_lib)

Sys.setenv(R_LIBS = "", R_LIBS_USER = sandbox_lib, R_LIBS_SITE = "NULL")
.libPaths(c(installer_lib, sandbox_lib), include.site = FALSE)
options(repos = c(CRAN = "https://cloud.r-project.org"))
install.packages("pak", lib = installer_lib)
pak::local_install(lib = sandbox_lib, upgrade = FALSE)

.libPaths(sandbox_lib, include.site = FALSE)
library(lubridate)

CoAirSensor::check_folder_and_file_structure("D:/R/Test")
CoAirSensor::check_excel_file("D:/R/Test")

# Download code here
CoAirSensor::save_clarity_to_csv()
CoAirSensor::save_purpleAir_to_csv()

# Instant report
CoAirSensor::generate_clarity_instant_report()
CoAirSensor::generate_purple_air_instant_report()

# Analysis - previous month
CoAirSensor::render_monthly_analysis_reports(start_date_of_month = Sys.time() - months(1))
