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
