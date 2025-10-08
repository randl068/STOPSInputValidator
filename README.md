STOPS Input Validator Script for R

This script operates within a standard STOPS run folder structure, using CTL files to determine the setup of each run, then referencing GTFS, District shapefiles, Station shapefiles, and the Fare Structure text file to detect any incongruities within.

You must provide the following inputs:
- CTL File Path
- Project route_id and GTFS Suffix
- A vector of routes to be defined as Fixed-Guideway (GTFS route_type 1), undefined routes will return warnings but no errors
- A vector of routes to be defined as Partial-Fixed-Guideway (GTFS route_type 0), undefined routes will return warnings but no errors

The script will return a formatted Excel workbook saved to a new folder in the same run folder as the input CTL file. 
'Error' represents critical issues that are likely to results in erroneous results or failed runs.
'Warning' represents more subjective issues that may be erroneous, but are not likely to cause substantial errors.

Please feel free to report any issues directly on GitHub or via email at HRandle@SRFConsulting.com
