# BRIDGE 1.0.1

- Fix error in the NTG-EDSD file where number of columns was hard-coded as 3 (maximum)

# BRIDGE 1.0.0

- Cleaned up plot functions to improve consistency and reduce code when possible
- Changed many helper functions to internal functions
- Updated README to include more details on package installation and use
- Updated pTau217 to handle pTau217/AB42 measures from the Lumipulse
- Add shortcuts in Quarto for retrieving data values, formatting, and creating flextables

# BRIDGE 0.9.5

- Improve ability to handle missing height data by carrying observation forward if 88.8 or missing
- Adjust MRI image detection to handle accidental duplication of scans
- Adjust activity.qmd to handle cases where the last file contains no activity data

# BRIDGE 0.9.4

- Update save_xnat_images to retrieve most recent MRI scan from XNAT for use in imaging section
- Add an internal to_proper function for use on Quarto formatting
- Remove centiloid value for TRC-DS study and instead use a high or not high classification
- Adjust date variables to improve consistency for the BOLD study

# BRIDGE 0.9.3

- Update Quarto sections to be able to handle example report for any study
- Rename test_jayhawk to TestJayhawk for the example report
- Add color and bold options to format_quarto

# BRIDGE 0.9.2

- Adjust legend positioning for the accelerometer plot as it was getting clipped from the png image
- Add logo for the TRC-DS Study
- Adjust the resources.tex file to only be included in the KUMC studies
- Add more flexible logo positioning for the different studies inside the logo-inject.lua file

# BRIDGE 0.9.1

- Update anthro and cognition sections to improve the detection of the most recent value
- Adjust PET section to work with the TRC-DS study and add cognitive decline detection

# BRIDGE 0.9.0

- Adjust the BRIDGE21 Report to work with data from the ABC-DS and TRC-DS studies

# BRIDGE 0.8.3

- Add weight history table under the most recent BMI and Weight plot for longitudinal studies
- Update accelerometer output to show a summary table of all available observations and plot of the most recent data

# BRIDGE 0.8.2

- Update activity.qmd file to be able to handle and output multiple timepoints of activity data
- Add lua filter to hanldle multiple study logos
- Update interpretation for the VeggieMeter results from the BOLD study
- Update imaging.qmd to better handle participants missing scans

# BRIDGE 0.8.1

- Add magrittr and cli as imports
- Update logic on how to handle variables from different studies that do not have the same name

# BRIDGE21 0.8.0

- Added new calculate_bmi and format_date functions to improve flexibility in the Quarto report framework
- Made minor updates to plotting functions to align with updated Quarto formatting and styling
- Removed the need to specify the `reports` argument in the `generate_report` function; reports can now be passed as unquoted arguments.
- Added Vineland Adaptive Behavior Scale to the cognition section
- Added VeggieMeter score to the lifestyle section
- Added metabolism (lipid and glucose) blood panels to blood section
- Incresed flexiblity of all quarto documents to be compatible with more Down syndrome studies
- Updated .Rbuildignore and internal file handling to reflect new Quarto structure

# BRIDGE21 0.7.0

- Added new variables to the csv file stored in extdata to accomodate additional Down syndrome studies

# BRIDGE21 0.6.0

- Create new helper functions to format Quarto, get values from the database, and join strings, calculate NTG-EDSD scores, and assist in report selection
- Restructure the Quarto document to prepare it for use by other Down syndrome studies

# BRIDGE21 0.5.0

- Added the Super Six infographic to the report before the resources section
- Added missing variables to the csv file stored in extdata
- Allow more control over manually adding report sections by separating APOE, MRI, and PET from blood and imaging
- Add a Shiny UI to update MRI images when the automatic detection fails to produce quality images for the report

# BRIDGE21 0.4.0

- Add example data set and list of variables included in the report
- Add an axial and sagittal image to be used when generating a sample report
- Create a new function called `save_xnat_images` that moves XNAT API code outside of the `generate_report` function
- Adjust the `generate_report` function to produce a sample report with `example_report` set to TRUE
- Add reports argument to allow manual control over the reports produced.

# BRIDGE21 0.3.0

- Add visual for body fat percentage from DXA scan
- Make DXA table and text conditional for bone mineral density
- Update visual for body mass index by removing history table
- Add weight history to DXA scan table
- Add BRIDGE21 hex sticker

# BRIDGE21 0.2.0

- Update formatting using Posit Air
- Changed NTG-EDSD to show domain scores
- Added modified cued recall test to report
- Change percentiles to overall and domain scores for DSMSE
- Updated MRI image search to work with DS-Cohort and ABC-DS studies on XNAT

# BRIDGE21 0.1.0

- Initial working version being distributed to participants.
- Includes visuals for blood pressure, physical activity, and body mass index
- Percentiles for Down Syndrome Mental State Exam (DSMSE)
- Overall Score for the NTG-EDSD
- Missing sections include APOE4, VO2 Peak, and Nutrition
