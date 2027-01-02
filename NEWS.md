# UAEopenCepApp 1.0.3

* The charts no longer give warnings with the newest versions of plotly and jsonlite.

# UAEopenCepApp 1.0.2

* 'About' in the user menu shows the versions, the licence, and related publications with DOI links.

# UAEopenCepApp 1.0.1

* The Results screen no longer reports an error while it waits for the first scenario.

# UAEopenCepApp 1.0.0

First release as a package of its own. It holds the screens, accounts, projects and background runs of
'cepaplatform' 0.21.0. All calculations are now in 'UAEopenCepa'.

* `create_example_platform()` makes a platform with invented data, so that every screen can be tried
  without GTAP data.
* Users, projects, scenarios and own regions and sectors of versions up to 0.21.0 are brought over with
  `bring_from_earlier_version()`, as before.
* The page 'Levels S1 to S4' no longer shows an error when no agreement has all four levels.
* Texts and default choices follow the country under study.
* `CEPA_TITLE` can give the platform another name.
