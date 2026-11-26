# Raw data

These files are not in the repo because of their size (the tax extract alone is over 200 MB). All come from [DC Open Data](https://opendata.dc.gov). Search for each dataset by name, download it as CSV (GeoJSON for the tracts), and save it in this folder. The scripts match files by the start of the name, so the default download names work.

| Dataset | File name starts with |
| --- | --- |
| Integrated Tax System Public Extract | `Integrated_Tax_System` |
| Computer Assisted Mass Appraisal - Residential | `Computer_Assisted_Mass_Appraisal` |
| Computer Assisted Mass Appraisal - Condominium | `CONDOMINIUM_CAMA` |
| Address Points | `Address_Points` |
| Metro Station Entrances (Regional) | `Metro_Station_Entrances` |
| Census Tracts in 2010 | `Census_Tracts_in_2010` (.geojson) |

Tract race and income (`data/acs2017.csv`) come from the Census API and are already included. `R/00_get_acs.R` rebuilds that file.
