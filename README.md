Residential environmental exposures and kidney health in SCAPIS
This repository accompanies a manuscript examining associations of long-term residential air pollution, road traffic noise, and greenness with kidney function and biomarkers of kidney damage.
Manuscript permalink inserted here once published:
This manuscript follows up on the analyses published in Kilbo Edlund et al., 2024 doi:10.1186/s12940-024-01108-9.

The main analyses use cross-sectional linear regression to relate 10-year average exposures to estimated glomerular filtration rate, urinary albumin-to-creatinine ratio, and urinary and plasma biomarkers of kidney damage.


DATA SOURCE

Participant data come from the Swedish CArdioPulmonary bioImage Study (SCAPIS). See the SCAPIS data access instructions for details on applying for access.
https://www.scapis.se/


R SCRIPTS

01_data retrieval and cleaning.R
Imports, cleans, and links SCAPIS participant, biomarker, and residential exposure data to prepare the analysis datasets.

02_core analyses.R
Fits the main regression models, examines co-exposures, site differences, effect modification, and exposure–response relationships, and exports results and figures.

03_icben analyses.R
Runs Poisson regression analyses of road traffic noise and kidney outcomes specifically for a presentation at the ICBEN conference in Copenhagen 2026.

05_table1.R
Produces Tables 1, 2, and S1, summarising participant characteristics and exposure distributions.

06_revision.R
Tests the sensitivity of urinary albumin-to-creatinine ratio results to the lower limits of quantification for urinary albumin and creatinine and generates Figure S6.
