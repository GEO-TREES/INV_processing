# Make raw tables to try the pages "Format raw data" of the Shiny app
# Run from the repository root: Rscript ./tests/fixture/raw_example/make.R

# The tables are simulated, in the layout a field team may keep them: other
# column names, diameters in mm, dates as day/month/year, status in words,
# and two censuses in the stem table. A few mistakes are planted, for the
# checks to find, see ./README.md

set.seed(42)
dir <- "./tests/fixture/raw_example"

plots <- data.frame(Name = c("MIO-01", "MIO-02", "MIO-03"), len = c(100, 100, 50),
  wid = c(100, 100, 50), lon = c(15.10, 15.20, 15.30), lat = c(-15.10, -15.20, -15.30))
taxa <- data.frame(
  Family = c("Fabaceae", "Fabaceae", "Fabaceae", "Fabaceae", "Combretaceae", "Phyllanthaceae"),
  Genus = c("Julbernardia", "Brachystegia", "Burkea", "Pterocarpus", "Combretum", "Pseudolachnostylis"),
  Species = c("paniculata", "spiciformis", "africana", "angolensis", "collinum", "maprouneifolia"),
  wd = c(0.78, 0.63, 0.75, 0.52, 0.71, 0.66))

# Stems of the census of 2024
stem <- do.call(rbind, lapply(seq_len(nrow(plots)), function(i) {
  n <- round(plots$len[i] * plots$wid[i] * 0.03)
  tx <- taxa[sample(nrow(taxa), n, replace = TRUE, prob = c(5, 4, 3, 1, 2, 1)), ]
  d <- round(pmax(50, exp(rnorm(n, log(140), 0.55))))
  x <- round(runif(n, 0, plots$len[i]), 1)
  y <- round(runif(n, 0, plots$wid[i]), 1)
  data.frame(PlotCode = plots$Name[i],
    Quadrat = paste0(LETTERS[pmin(x %/% 25, plots$len[i] / 25 - 1) + 1],
      pmin(y %/% 25, plots$wid[i] / 25 - 1) + 1),
    TreeTag = seq_len(n), StemTag = seq_len(n), DBH_mm = d, `POM (m)` = 1.3,
    Family = tx$Family, Genus = tx$Genus, Species = tx$Species,
    Status = sample(c("alive", "dead", "dead fallen"), n, replace = TRUE, prob = c(90, 7, 3)),
    Flags = sample(c("", "lean", "broken", "lean;hollow"), n, replace = TRUE, prob = c(85, 7, 5, 3)),
    Date = format(as.Date("2024-06-03") + i + sample(0:2, n, replace = TRUE), "%d/%m/%Y"),
    X = x, Y = y,
    Height_m = round((1.3 + 22 * (1 - exp(-0.05 * d / 10))) * exp(rnorm(n, 0, 0.12)), 1),
    Comments = "", Census = 2024, check.names = FALSE, stringsAsFactors = FALSE)
}))
# Heights of a third of the stems only, and none of fallen stems
stem$Height_m[runif(nrow(stem)) > 0.33 | stem$Status == "dead fallen"] <- NA
# Some trees have two stems, with the same tree tag
multi <- sample(which(stem$Status == "alive"), 25)
extra <- stem[multi, ]
extra$StemTag <- max(stem$StemTag) + seq_along(multi)
extra$DBH_mm <- round(extra$DBH_mm * runif(length(multi), 0.5, 0.9))
extra$X <- extra$X + 0.2
extra$Height_m <- NA
stem <- rbind(stem, extra)
stem <- stem[order(stem$PlotCode, stem$TreeTag, stem$StemTag), ]
rownames(stem) <- NULL

# The census of 2019: the same stems, smaller, without heights
old <- stem[runif(nrow(stem)) > 0.05, ]
old$DBH_mm <- round(old$DBH_mm * runif(nrow(old), 0.9, 0.99))
old$Status <- ifelse(old$Status == "alive" | runif(nrow(old)) > 0.5, "alive", old$Status)
old$Date <- format(as.Date(old$Date, "%d/%m/%Y") - 365 * 5 - 8, "%d/%m/%Y")
old$Height_m <- NA
old$Census <- 2019

# Mistakes in the census of 2024, by plot and stem tag
at <- function(plot, k) which(stem$PlotCode == plot & stem$Status == "alive")[k]
i <- at("MIO-01", 10); stem$DBH_mm[i] <- "12o"                      # not a number
i <- at("MIO-01", 20); stem$DBH_mm[i] <- 2450                       # very large diameter
i <- at("MIO-01", 30); stem$DBH_mm[i] <- NA                         # alive, no diameter
i <- at("MIO-01", 40); stem$StemTag[i] <- stem$StemTag[at("MIO-01", 41)]  # tag used twice
i <- at("MIO-02", 10); stem$X[i] <- 140                             # outside the plot
i <- at("MIO-02", 20); stem$Genus[i] <- "Brachystigia"              # misspelt
i <- at("MIO-02", 30); stem$Date[i] <- sub("2024", "2014", stem$Date[i])  # wrong year
i <- which(stem$PlotCode == "MIO-02" & !is.na(stem$Height_m))[5]; stem$Height_m[i] <- 95
i <- at("MIO-03", 10); stem$Status[i] <- "?"                        # a value to translate
i <- at("MIO-03", 20); stem$`POM (m)`[i] <- 13                      # 13 for 1.3
stem$Comments[at("MIO-03", 5)] <- "termite mound at base"

all <- rbind(old, stem)
write.csv(all, file.path(dir, "stems_2019_2024.csv"), row.names = FALSE, na = "")

# Plots, with a semicolon between columns and a decimal comma
write.table(data.frame(Name = plots$Name, `Length (m)` = plots$len, `Width (m)` = plots$wid,
  `Min DBH (cm)` = c("5,0", "5,0", "2,5"), check.names = FALSE),
  file.path(dir, "plots.csv"), sep = ";", row.names = FALSE, quote = FALSE)

# Plot corners, as longitude and latitude
corners <- do.call(rbind, lapply(seq_len(nrow(plots)), function(i) {
  px <- c(0, 0, 1, 1) * plots$len[i]
  py <- c(0, 1, 1, 0) * plots$wid[i]
  data.frame(plot = plots$Name[i], corner = c("SW", "NW", "NE", "SE"), px = px, py = py,
    lon = round(plots$lon[i] + px / (111320 * cos(plots$lat[i] * pi / 180)) +
      rnorm(4, 0, 1e-5), 6),
    lat = round(plots$lat[i] + py / 110574 + rnorm(4, 0, 1e-5), 6))
}))
write.csv(corners, file.path(dir, "corners.csv"), row.names = FALSE)

# Height-diameter measurements of trees outside the plots: diameter in cm
n <- 120
tx <- taxa[sample(nrow(taxa), n, replace = TRUE), ]
d <- round(exp(rnorm(n, log(18), 0.6)), 1)
ht <- data.frame(Plot = sample(plots$Name, n, replace = TRUE), `DBH (cm)` = d,
  `Total height (m)` = round((1.3 + 22 * (1 - exp(-0.05 * d))) * exp(rnorm(n, 0, 0.12)), 1),
  Genus = tx$Genus, Species = tx$Species, check.names = FALSE)
ht$`Total height (m)`[7] <- "broken"                                # not a number
write.csv(ht, file.path(dir, "heights.csv"), row.names = FALSE)

# Wood density, in kg m-3, with one name which no stem has
wd <- data.frame(Species = c(paste(taxa$Genus, taxa$Species), "Erythrophleum africanum"),
  `WD (kg m-3)` = c(taxa$wd, 0.82) * 1000, SD = c(40, 55, 35, 60, 45, 50, 40),
  Samples = c(8, 6, 5, 3, 4, 3, 2), check.names = FALSE)
wd$`WD (kg m-3)`[4] <- 0.52                                         # in g cm-3 by mistake
write.csv(wd, file.path(dir, "wood_density.csv"), row.names = FALSE)

# Repeat diameter measurements of 40 stems of MIO-01, by another team
ok <- which(stem$PlotCode == "MIO-01" & stem$Status == "alive" &
  !is.na(suppressWarnings(as.numeric(stem$DBH_mm))) & !duplicated(stem$StemTag))
ok <- ok[as.numeric(stem$DBH_mm[ok]) < 1000]
k <- sample(ok, 40)
rp <- data.frame(PlotCode = "MIO-01", StemTag = stem$StemTag[k],
  DBH_mm = round(as.numeric(stem$DBH_mm[k]) + rnorm(40, 0, 2)), `POM (m)` = 1.3,
  Date = "2024-06", Team = "B", check.names = FALSE)
rp$StemTag[3] <- 99999                                              # not in the stem table
rp$DBH_mm[8] <- round(rp$DBH_mm[8] / 10)                            # typed in cm
write.csv(rp, file.path(dir, "repeat_diameters.csv"), row.names = FALSE)

# Bounds of the 25 m quadrats, with one quadrat of MIO-03 left out
sub <- do.call(rbind, lapply(seq_len(nrow(plots)), function(i) {
  g <- expand.grid(a = seq_len(plots$len[i] / 25), b = seq_len(plots$wid[i] / 25))
  data.frame(Plot = plots$Name[i], Quadrat = paste0(LETTERS[g$a], g$b),
    Xmin = (g$a - 1) * 25, Xmax = g$a * 25, Ymin = (g$b - 1) * 25, Ymax = g$b * 25)
}))
sub <- sub[!(sub$Plot == "MIO-03" & sub$Quadrat == "B2"), ]
write.csv(sub, file.path(dir, "quadrats.csv"), row.names = FALSE)
