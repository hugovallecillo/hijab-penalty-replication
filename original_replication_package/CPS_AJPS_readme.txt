
README file for "The Hijab Penalty: Feminist Backlash Against Muslim Immigrants"


Authors: 
Donghyun Danny Choi (dannychoi@pitt.edu)
Mathias Poertner (poertner@tamu.edu)
Nicholas Sambanis (sambanis@sas.upenn.edu)

---------------
Preamble 
---------------

This file provides the names of all other files contained in the Dataverse Dataset, along with a brief description of each one.

All data analysis in this article were carried out using R (version 3.6.3) for Mac run on macOS Catalina (10.15.6)

--------------------------------------------------
Analysis Data Sets (Main Paper and Appendix)
--------------------------------------------------

1. Main field experiment outcome data set
* mainoutcome.csv: csv file with main field experimental outcome data


2. Randomization sheet with treatment condition information
* phonecall1.csv, phonecall2.csv, phonecall3.csv 
* phonecall4.csv, phonecall5.csv, phonecall6.csv


3. Post-field experiment survey
* postsurvey.csv: csv file with post-intervention survey data


4. Research site list
* StationList_west.csv: list of stations and geocodes for research sites in West Germany
* StationList_east.csv: list of stations and geocodes for research sites in East Germany


5. Shape files for Germany (at the Bundesland level)
* DEU_adm1.cpg
* DEU_adm1.dbf
* DEU_adm1.prj
* DEU_adm1.shp
* DEU_adm1.shx


6. Raw data for the implicit attitude test
* iatdata.csv


7. Survey data used in the mechanisms section of the paper
* hijabsurvey.csv


8. Survey data for manipulation check (appendix)
* debriefing_pilot.csv
* debriefing_followup.csv

9. Data for Figure A3 in the SI Appendix cannot be shared to the AJPS dataverse due to usage guidelines. Please reference FigureA3.R for the analysis code to generate Figure A3.

To access the file, visit: https://doi.org/10.4232/1.13029. 


Source:
Allerbeck, Klaus, Allmendinger, Jutta, Andreß, Hans-Jürgen, Bauernschuster, Stefan, 
Bürklin, Wilhelm, Diekmann, Andreas, Feger, Hubert, . . . (2018). 
Allgemeine Bevölkerungsumfrage der Sozialwissenschaften ALLBUS - 
Kumulation 1980-2016. GESIS Datenarchiv, Köln. 
ZA4586 Datenfile Version 1.0.0,
# https://doi.org/10.4232/1.13029. 
# Last retrieved 04/03/2020. 



-------------------
Analysis Code
-------------------

1. DataAnalysis_GenderExp.R
Code to clean the raw data, recode variables needed for the analysis, as well as conduct all analysis. 


2. FigureA3.R
Code to clean the ALLBUS data, recode variables needed for analysis, and generate FigureA3 in the SI Appendix.


3. CPS_AJPS_Markdown.Rmd
R markdown file that once executed, generates and *compiles* all figures and tables in the main text of the paper and the SI Appendix, except for Figure A3, which needs to be run separately.


-------------------
Other
-------------------

1. CPS_AJPS_Codebook.pdf
Codebook for variables included in replication data.