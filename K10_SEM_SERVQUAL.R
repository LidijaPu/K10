# =====================================================================
# Autorės: Lidija Puščiūtė, Darja Baranova
# K10(15) – SEM: paslaugų kokybė, studentų pasitenkinimas ir lojalumas
# Duomenys: M. Suru (2020), Zenodo, doi:10.5281/zenodo.4277813 (failas servqual.sav)
# =====================================================================

# 1.1 Bibliotekos
library(haven)    # .sav failo nuskaitymui
library(psych)    # describe(), mardia() – normalumas, alpha() – Cronbacho alfa
library(lavaan)   # sem() – struktūrinių lygčių modelis (rekomenduojamas paskaitoje)
library(semPlot)  # semPaths() – modelio grafikas

# 1.2 Nuskaitymas ir valymas
duom <- as.data.frame(read_sav("servqual.sav"))
nrow(duom)

psq <- grep("PSQ", names(duom), value = TRUE)    # suvokiamos kokybės klausimai (36)
sat <- c("Education_Received", "University", "Scholarshp", "Location", "Recommendation")

# reikšmės ne iš 1–7 (11, 22, ..., 77) – įvedimo klaidos, keičiame į NA
for (v in c(psq, sat)) duom[[v]][!(duom[[v]] %in% 1:7)] <- NA
sum(!complete.cases(duom[, c(psq, sat)]))         # kiek eilučių su klaidomis / praleistomis

d <- na.omit(duom[, c(psq, sat)])
d <- as.data.frame(lapply(d, as.numeric))         # nuimamos SPSS etiketės
nrow(d)

# 1.3 Patikimumas (Cronbacho α)
dims <- c(ASS = "Pasitikėjimas", REL = "Patikimumas", ACC = "Prieinamumas",
          RES = "Reagavimas", EMP = "Individualus dėmesys", TAN = "Materialinė aplinka")
for (g in names(dims))
  cat(dims[g], ": alfa =", round(psych::alpha(d[, grep(paste0(g, "$"), psq)])$total$raw_alpha, 3), "\n")
cat("Pasitenkinimas: alfa =", round(psych::alpha(d[, sat[1:3]])$total$raw_alpha, 3), "\n")
cat("Lojalumas: alfa =", round(psych::alpha(d[, sat[4:5]])$total$raw_alpha, 3), "\n")

# 1.4 Dimensijų koreliacijos
vid <- sapply(names(dims), function(g) rowMeans(d[, grep(paste0(g, "$"), psq)]))
round(cor(vid), 2)

# ---------------------------------------------------------------------
# 2. Normalumas
# ---------------------------------------------------------------------
mod <- c("VAR0003PSQASS", "VAR0005PSQASS", "VAR0002PSQASS",
         "VAR00030PSQTAN", "VAR00035PSQTAN", "VAR00032PSQTAN",
         "Education_Received", "University", "Scholarshp", "Location", "Recommendation")
round(describe(d[, mod])[, c("mean", "sd", "skew", "kurtosis")], 2)
mardia(d[, mod], plot = FALSE)

# ---------------------------------------------------------------------
# 3. Pradinis modelis: 6 dimensijos → pasitenkinimas
# ---------------------------------------------------------------------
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

# 4.2 Modelio lygtys
modelis <- '
  # matavimo modelis
  PASITIKEJIMAS  =~ VAR0003PSQASS + VAR0005PSQASS + VAR0002PSQASS
  APLINKA        =~ VAR00030PSQTAN + VAR00035PSQTAN + VAR00032PSQTAN
  PASITENKINIMAS =~ Education_Received + University + Scholarshp
  LOJALUMAS      =~ Location + Recommendation
  # struktūrinis modelis
  PASITENKINIMAS ~ g1*PASITIKEJIMAS + g2*APLINKA
  LOJALUMAS      ~ b1*PASITENKINIMAS
  # netiesioginis poveikis lojalumui = kelių koeficientų sandauga
  netiesiog_pasitikejimas := g1*b1
  netiesiog_aplinka       := g2*b1
'
fit <- sem(modelis, data = d)
summary(fit, standardized = TRUE, rsquare = TRUE)

# 4.3 Modelio tinkamumas
fm <- fitMeasures(fit, c("chisq", "df", "pvalue", "rmsea", "rmsea.ci.lower", "rmsea.ci.upper", "cfi", "tli"))
round(fm, 3)
cat("NC = chi^2/df =", round(fm["chisq"] / fm["df"], 2), "\n")

# 4.6 Modelio grafikai
# standartizuoti įverčiai
semPaths(fit, what = "std", whatLabels = "std", layout = "tree2", rotation = 2,
         edge.label.cex = 0.9, sizeMan = 6, sizeLat = 9, nCharNodes = 0,
         residuals = TRUE, intercepts = FALSE, edge.color = "black",
         title = FALSE, mar = c(3, 3, 3, 3))

# nestandartizuoti įverčiai
semPaths(fit, what = "est", whatLabels = "est", layout = "tree2", rotation = 2,
         edge.label.cex = 0.9, sizeMan = 6, sizeLat = 9, nCharNodes = 0,
         residuals = TRUE, intercepts = FALSE, edge.color = "black",
         title = FALSE, mar = c(3, 3, 3, 3))
