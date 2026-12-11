# Mode of birth dashboard

A historical Shiny prototype for exploring how mode of delivery varied across Scottish health boards and financial years. It lets you filter by induction type and compare selected boards with the Scotland line. The plotted rate is per 1,000 live births in the selected induction groups.

[app.R](app.R) reads the committed `data.rds` snapshot. [set up.R](set%20up.R) documents how that snapshot was built from NHS Scotland open data and a geography lookup, and overwrites it if run. Those source URLs are historical.

[Original hosted prototype](https://jamesmcmahon.shinyapps.io/Mode_of_birth_dashboard/). This is not a current official statistics dashboard.
