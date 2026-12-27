# UAEopenCepApp

A web platform for ministries and research teams that study trade agreements. Users sign in, build a
scenario, run it in the background, compare results and download a report. The models are in
[UAEopenCepa](https://github.com/brassbe1982/UAEopenCepa).

## Install

```r
# install.packages("remotes")
remotes::install_github("brassbe1982/UAEopenCepa")
remotes::install_github("brassbe1982/UAEopenCepApp")
```

## Try it with invented data

```r
library(UAEopenCepApp)
folder <- create_example_platform("example-platform")
create_first_admin(folder)          # asks for a password in RStudio
shiny::runApp(run_app(folder))      # sign in as "admin"
```

## With real data

GTAP data and GTAP's models are not in this package, and need a licence. The tutorial "Real data, other models
and other countries" of UAEopenCepa shows how to build a dataset and a baseline. Save them as
`model/dataset.rds` and `model/baseline.rds` in the platform's folder, and those of GDyn and GETAB-D in `model/gdyn/`
and `model/getab-d/`. Never put this folder in a public repository.

## Settings

| Environment variable | What it does |
|---|---|
| `CEPA_FOLDER` | The platform's folder |
| `CEPA_TITLE` | The name at the top of every page |
| `CEPA_ADMIN_PASSWORD` | The first administrator's password, on a server without RStudio |
| `CEPA_IDLE_MINUTES` | Minutes without use before a user is signed out (30) |
| `CEPA_DATABASE` | `sqlite` (default) or `postgresql`, with the usual `PG` variables |
| `CEPA_GITHUB` | The address behind the GitHub link |
| `CEPA_BROWSER` | The Chrome or Edge program that makes PDF reports |

## Related publications by the author

Background to the package. For the models, cite the sources that the reports name.

* Niankara, I., Aljallad, Y., Soussi, O., Maghrabi, K., Alkhyeli, M. and Alghool, S. (2025). The Impact of Artificial Intelligence on Fresh Graduate Labor Demand: A Theoretical and Empirical Analysis with Industry and Firm Heterogeneity. *2025 Global Congress on Emerging Technologies (GCET)*, 181-190, IEEE. [doi:10.1109/GCET68529.2025.11450624](https://doi.org/10.1109/GCET68529.2025.11450624)
* Niankara, I. and Gnegne, Y. (2025). Mapping the Intellectual Structure and Emerging Trends in Artificial Intelligence Applications to Social Network Analysis: A Bibliometric and Network Perspective (2010-2024). *2025 12th International Conference on Social Networks Analysis, Management and Security (SNAMS)*, 124-131, IEEE. [doi:10.1109/SNAMS67467.2025.11391230](https://doi.org/10.1109/SNAMS67467.2025.11391230)
* Niankara, I. (2024). Evaluating the influence of digital strategy on the interplay between quality certification and sales performance using data science and machine learning algorithms. *Journal of Open Innovation: Technology, Market, and Complexity*, 10(3), 100354. [doi:10.1016/j.joitmc.2024.100354](https://doi.org/10.1016/j.joitmc.2024.100354)
* Niankara, I. (2023). The impact of financial inclusion on digital payment solution uptake within the Gulf Cooperation Council Economies. *International Journal of Innovation Studies*, 7(1), 1-17. [doi:10.1016/j.ijis.2022.09.004](https://doi.org/10.1016/j.ijis.2022.09.004)
* Niankara, I. and Traoret, R. I. (2023). Towards an encompassing concept of remittance in the digital era: Assessing the role of formal banking and mobile money accounting in its spatial flow. *Journal of Open Innovation: Technology, Market, and Complexity*, 9(3), 100107. [doi:10.1016/j.joitmc.2023.100107](https://doi.org/10.1016/j.joitmc.2023.100107)
* Niankara, I. (2022). Sustainability through open data sharing and reuse in the Digital Economy. *2022 International Arab Conference on Information Technology (ACIT)*, 1-11, IEEE. [doi:10.1109/ACIT57182.2022.9994191](https://doi.org/10.1109/ACIT57182.2022.9994191)
* Niankara, I. (2022). Empirical Analysis of the Global Supply and Demand of Entrepreneurial Finance: A Random Utility Theory Perspective. *Journal of Open Innovation: Technology, Market, and Complexity*, 8(1), 26. [doi:10.3390/joitmc8010026](https://doi.org/10.3390/joitmc8010026)
* Niankara, I. (2022). Government and private sectors' electronic transfer practices and financial inclusion in the economic community of the West African States. *International Journal of Finance & Economics*, 27(4), 4018-4047. [doi:10.1002/ijfe.2357](https://doi.org/10.1002/ijfe.2357)

## Licence

GPL-3. Written by Ibrahim Niankara, funded by BRASS Digital Lab.
