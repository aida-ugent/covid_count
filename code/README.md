# Lives saved by COVID-19 vaccination - update
 Calculate number of lives saved by COVID-19 vaccination in populations aged 25 years or older.
 
 Authors: Margaux Mesle (meslem@who.int) with help from Jeremy Brown
 
 The repository accompanies the manuscript entitled: "Estimated number of lives directly saved by COVID-19 vaccination programs in the WHO European Region, December 2020 to March 2023" 
 
Please note that aggregated, weekly country level, age-group specific data will need to be provided as well as weekly, country level, age group specific vaccination data for the script to run. 

 Data sources:
- *Mortality and vaccine doses per week and age group*: The European Surveillance System (TESSy) (curated by European Centre for Disease Prevention and Control)
- *Non-EU/EEA country populations*: United Nations, Department of Economic and Social Affairs, Population Division (2022). World Population Prospects 2022, Online Edition. Rev. 1. (De facto population in a country, area or region as of 1 July; last year of data: 2021) https://population.un.org/wpp/Download/Standard/Population/
- *EU/EEA country populations*: Eurostat, Demo_pjan (population as of 1 January by country, year, age and gender; last accessed on 2023-03-05; last year of data: 2022) https://ec.europa.eu/eurostat/databrowser/product/view/demo_pjan 
- *Population of Estonia*: https://www.stat.ee/en (accessed May 2023)
- *Population of Italy*: https://demo.istat.it/ (accessed April 2023)
- *Population of Malta*: https://nso.gov.mt/wp-content/uploads/Census-of-Population-2021-volume1-final.pdf (accessed May 2023)
- *Population of North Macedonia*: https://www.stat.gov.mk/PrikaziSoopstenie_en.aspx?rbrtxt=146 (accessed May 2023)
- *Population of Poland*: https://stat.gov.pl/en/topics/population/ (accessed May 2023)
- *Population of Portugal*: https://www.ine.pt/xportal/xmain?xpid=INE&xpgid=ine_indicadores&indOcorrCod=0002721&contexto=bd&selTab=tab2&xlang=en (accessed April 2023)
- *Population of Sweden*: https://www.scb.se/en/finding-statistics/statistics-by-subject-area/population/population-composition/population-statistics/ (accessed May 2023)
- *Population of Switzerland*: Available from: https://www.bfs.admin.ch/bfs/en/home/statistics/catalogues-databases/tables.assetdetail.24885268.html (accessed April 2023)
- *Population of United Kingdom (England, Scotland and Wales)*: https://www.ons.gov.uk/peoplepopulationandcommunity/populationandmigration/populationestimates/datasets/populationestimatesforukenglandandwalesscotlandandnorthernireland (accessed May 2023)
- *Population of Kosovo (all references to Kosovo in this document should be understood to be in the context of the United Nations Security Council resolution 1244 (1999))*: https://ask.rks-gov.net/en/kosovo-agency-of-statistics (accessed May 2023)

Original version of analysis: publication pending

## Python translation

The repository now contains a Python implementation of the preprocessing workflow in `code_python/`. Run

```
python -m code_python.preprocessing --reporting-week 2023-W12 --data-reporting-week 2023-W19
```

to regenerate the intermediate dataset (`Outputs_python/expected_cases_<reporting_week>.parquet`). The notebooks in `code_python/notebooks/` provide quick summaries and plots based on that file.
