# Raw tables to try the pages "Format raw data"

Simulated tables of three plots, in the layout a field team may keep them, made by `./make.R`. They are not in the GEO-TREES format. Upload them on the first page of "Format raw data" in the Shiny app.

| File | Upload as | Choices to make |
|---|---|---|
| `stems_2019_2024.csv` | Raw stem table | Site ID and acquisition ID are typed. Diameter in mm. Date format DD/MM/YYYY. Two code columns, `Status` and `Flags`, the second with codes separated by a semicolon. Keep the census 2024. |
| `plots.csv` | Raw plot table | Read with a semicolon and a decimal comma. Length, width and minimum diameter differ between plots. |
| `corners.csv` | Raw table of GNSS points | Longitude and latitude. |
| `heights.csv` | Raw table of height-diameter measurements | Diameter in cm. Names from genus and species. |
| `wood_density.csv` | Raw table of wood density measurements | Wood density and its standard deviation in kg m-3. |
| `repeat_diameters.csv` | Raw table of repeat diameter measurements | Diameter in mm. Date format YYYY-MM. |
| `quadrats.csv` | Raw table of field subplot bounds | Bounds of 25 m quadrats, in m. |

## Mistakes which are planted

In the census of 2024 of the stem table:

* A diameter which is not a number, `12o`, in MIO-01: an error, so "Use these tables" is blocked until it is corrected in the file and the file is uploaded again.
* A diameter of 2450 mm, and a live stem without a diameter, in MIO-01.
* A stem tag used twice in MIO-01.
* A stem with X = 140 in the 100 m plot MIO-02.
* A genus misspelt as `Brachystigia`, and a date in 2014, in MIO-02.
* A height of 95 m in MIO-02.
* A status `?`, and a point of measurement of 13 for 1.3, in MIO-03.

In the other tables:

* `heights.csv`: a height which is not a number, `broken`, also an error.
* `wood_density.csv`: a name which no stem has, and a wood density typed in g cm-3.
* `repeat_diameters.csv`: a stem tag which is not in the stem table, also an error, and a diameter typed in cm.
* `quadrats.csv`: quadrat B2 of MIO-03 is left out.

Some records are flagged without a planted mistake, e.g. stems below the minimum diameter of the plot.
