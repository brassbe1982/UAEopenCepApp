# UAEopenCepApp

What would a trade agreement change, for whom, and how sure can we be? UAEopenCepApp is a web platform, built
with Shiny, that lets ministries and research teams answer these questions without writing code. The models behind
it are in [UAEopenCepa](https://github.com/brassbe1982/UAEopenCepa), which simulates trade agreements year by year
with dynamic general equilibrium models of world trade, solved entirely in R.

![The Results screen for an agreement between two invented countries](https://raw.githubusercontent.com/brassbe1982/UAEopenCepApp/main/.github/images/results.png)

*The Results screen, with the invented economy that comes with the package.*

* **Build scenarios on screen.** Combine tariff cuts, lower trade costs and investment measures, and choose the years.
* **Three models.** GETAB-D comes with UAEopenCepa. It contains GTAP-RD and GDyn as special cases, and adds foreign
  investment by country pair, migrant workers who respond to wages and send money home, and state-held foreign assets.
  GTAP-RD and GDyn themselves run from your own copy of GTAP's files.
* **Results for decisions.** See GDP, GDP per person, income of nationals, trade, investment and jobs by sector, and
  compare agreements side by side.
* **Doubt is part of the result.** With GETAB-D, results can be shown with weaker and stronger responses.
* **Reports in four formats.** Download Word, PowerPoint, Excel or PDF.
* **Made for teams.** Users sign in, runs continue in the background, and projects have members and roles.

It was made for the agreements of the United Arab Emirates. Any other country can be the one under study. Tutorials and
help are on the [website of UAEopenCepa](https://brassbe1982.github.io/UAEopenCepa/).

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

## What to know before you use results

* The models compare policies. They do not forecast.
* GETAB-D is new and has not been reviewed by others. Its results depend on uncertain responses, so report the range with them.
* More migrant workers can raise GDP while GDP per person falls. Report GDP, GDP per person and the income of nationals together.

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

GPL-3. Written by Ibrahim Niankara, funded by BRASS Digital Lab. See `citation("UAEopenCepApp")`.
