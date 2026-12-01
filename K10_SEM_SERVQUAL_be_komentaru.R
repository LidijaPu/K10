library(haven)
library(psych)
library(lavaan)
library(semPlot)

duom <- as.data.frame(read_sav("servqual.sav"))
nrow(duom)

psq <- grep("PSQ", names(duom), value = TRUE)
sat <- c("Education_Received", "University", "Scholarshp", "Location", "Recommendation")

for (v in c(psq, sat)) duom[[v]][!(duom[[v]] %in% 1:7)] <- NA
sum(!complete.cases(duom[, c(psq, sat)]))

d <- na.omit(duom[, c(psq, sat)])
d <- as.data.frame(lapply(d, as.numeric))
nrow(d)

dims <- c(ASS = "Pasitikėjimas", REL = "Patikimumas", ACC = "Prieinamumas",
          RES = "Reagavimas", EMP = "Individualus dėmesys", TAN = "Materialinė aplinka")
for (g in names(dims))
  cat(dims[g], ": alfa =", round(psych::alpha(d[, grep(paste0(g, "$"), psq)])$total$raw_alpha, 3), "\n")
cat("Pasitenkinimas: alfa =", round(psych::alpha(d[, sat[1:3]])$total$raw_alpha, 3), "\n")
cat("Lojalumas: alfa =", round(psych::alpha(d[, sat[4:5]])$total$raw_alpha, 3), "\n")

vid <- sapply(names(dims), function(g) rowMeans(d[, grep(paste0(g, "$"), psq)]))
round(cor(vid), 2)

mod <- c("VAR0003PSQASS", "VAR0005PSQASS", "VAR0002PSQASS",
         "VAR00030PSQTAN", "VAR00035PSQTAN", "VAR00032PSQTAN",
         "Education_Received", "University", "Scholarshp", "Location", "Recommendation")
round(describe(d[, mod])[, c("mean", "sd", "skew", "kurtosis")], 2)
mardia(d[, mod], plot = FALSE)

m0 <- paste0(
  paste(sapply(names(dims), function(g)
    paste0(g, " =~ ", paste(grep(paste0(g, "$"), psq, value = TRUE), collapse = " + "))),
    collapse = "\n"),
  "\nSAT =~ ", paste(sat, collapse = " + "),
  "\nSAT ~ ASS + REL + ACC + RES + EMP + TAN")
fit0 <- sem(m0, data = d)
round(fitMeasures(fit0, c("chisq", "df", "pvalue", "rmsea", "cfi")), 3)
ss0 <- standardizedSolution(fit0)
ss0[ss0$op == "~", c("lhs", "rhs", "est.std", "pvalue")]

modelis <- '
  PASITIKEJIMAS  =~ VAR0003PSQASS + VAR0005PSQASS + VAR0002PSQASS
  APLINKA        =~ VAR00030PSQTAN + VAR00035PSQTAN + VAR00032PSQTAN
  PASITENKINIMAS =~ Education_Received + University + Scholarshp
  LOJALUMAS      =~ Location + Recommendation
  PASITENKINIMAS ~ g1*PASITIKEJIMAS + g2*APLINKA
  LOJALUMAS      ~ b1*PASITENKINIMAS
  netiesiog_pasitikejimas := g1*b1
  netiesiog_aplinka       := g2*b1
'
fit <- sem(modelis, data = d)
summary(fit, standardized = TRUE, rsquare = TRUE)

fm <- fitMeasures(fit, c("chisq", "df", "pvalue", "rmsea", "rmsea.ci.lower", "rmsea.ci.upper", "cfi", "tli"))
round(fm, 3)
cat("NC = chi^2/df =", round(fm["chisq"] / fm["df"], 2), "\n")

semPaths(fit, what = "std", whatLabels = "std", layout = "tree2", rotation = 2,
         edge.label.cex = 0.9, sizeMan = 6, sizeLat = 9, nCharNodes = 0,
         residuals = TRUE, intercepts = FALSE, edge.color = "black",
         title = FALSE, mar = c(3, 3, 3, 3))

semPaths(fit, what = "est", whatLabels = "est", layout = "tree2", rotation = 2,
         edge.label.cex = 0.9, sizeMan = 6, sizeLat = 9, nCharNodes = 0,
         residuals = TRUE, intercepts = FALSE, edge.color = "black",
         title = FALSE, mar = c(3, 3, 3, 3))
