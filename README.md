# hijab-penalty-replication

Replication and extension of Choi, Poertner, and Sambanis (2023), "The Hijab Penalty," *AJPS* 67 (2): 291–306. https://doi.org/10.1111/ajps.12627. Appendix under "supporting information".

## Files

- `VallecilloArenillas_Hugo_hijab_replication_report.Rmd`: essay and all code.
- `VallecilloArenillas_Hugo_hijab_replication_report.pdf`: knitted essay.
- `mainoutcome.csv`, `phonecall1–6.csv`: authors' data.
- `afd_ew2019_stations.csv`: AfD vote share (2019 European election) by station district.
- `ew19_arbtab2.pdf`: official source of the AfD shares (Die Bundeswahlleiterin).
- `original_replication_package/`: authors' replication package (Harvard Dataverse, doi:10.7910/DVN/DL8SZL), unchanged.

## To reproduce

Keep the Rmd and CSV files in one folder and knit the Rmd (R packages: dplyr, lubridate, estimatr, fixest). Changes to the authors' code are listed at the top of the Rmd's data chunk.
