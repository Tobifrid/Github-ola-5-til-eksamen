##############################################################################
# OLA 5 - Opgave 3: Spørgeskema og Cumulative Link Models
#
# Spørgsmål: "Hvordan ser du mulighederne for at låne penge til din virksomhed?"
# Data:      regnskaber_industri_transport_byg_5_25000_ansatte_anonym.csv
#            (4.484 virksomheder, 228 variable: svar + regnskabstal 2016-2021)
#
# 3.1 Grafisk illustration af fordelingen af svarene
# 3.2 Cumulative Link Model (clm) med selvvalgte forklarende variable
# 3.3 Grafisk illustration af én forklarende variabel mod spørgsmålet
#
# Pakke: ordinal (Christensen, "Cumulative Link Models for Ordinal
#        Regression with the R Package ordinal")
##############################################################################

# install.packages("ordinal")   # kun første gang
library(ordinal)


##############################################################################
# 0. Indlæs data
##############################################################################

# Filen er en dansk csv: ; som skilletegn, , som decimaltegn -> read.csv2.
# Den er gemt i latin1 (ikke UTF-8), ellers bliver æ, ø og å til volapyk.
# check.names = FALSE beholder de originale kolonnenavne med mellemrum.
df <- read.csv2("regnskaber_industri_transport_byg_5_25000_ansatte_anonym.csv",
                fileEncoding = "latin1", check.names = FALSE)

dim(df)              # 4.484 virksomheder og 228 kolonner
names(df)[1:12]      # svaret + stamdata (ansatte, branche osv.)

# Regnskabstallene findes for 2016-2021, men 2021 mangler for næsten alle
# (3.985 NA). Derfor bruger vi 2020, som er det nyeste hele regnskabsår.
colSums(is.na(df[, c("Soliditetsgrad 2021 (%)", "Soliditetsgrad 2020 (%)")]))


##############################################################################
# 1. Gør svaret klar som ordinal variabel
##############################################################################

svar <- df[[1]]                # første kolonne er spørgsmålet
table(svar, useNA = "ifany")

# Datarens:
# - "Dårlig" (22 svar) er en stavevariant af "Dårlige" og lægges sammen med den
# - "Ved ikke" (51 svar) har ingen plads på skalaen og sættes til NA
svar[svar == "Dårlig"]   <- "Dårlige"
svar[svar == "Ved ikke"] <- NA

# Svarene har en naturlig rækkefølge (fra dårlig til god). Det gør y ORDINAL:
# kategorierne kan rangeres, men afstanden mellem dem er ukendt.
# Derfor ikke lineær regression (kræver tal med faste afstande)
# og ikke almindelig logistisk regression (kun to udfald).
niveauer <- c("Meget dårlige", "Dårlige", "Neutrale", "Gode", "Meget gode")

# ordered = TRUE: Meget dårlige < Dårlige < Neutrale < Gode < Meget gode
df$laan <- factor(svar, levels = niveauer, ordered = TRUE)
table(df$laan, useNA = "ifany")


##############################################################################
# Opgave 3.1 - Fordelingen af svarene
##############################################################################

antal  <- table(df$laan)                     # antal svar pr. kategori
andele <- round(100 * prop.table(antal), 1)  # procent af dem der har svaret
andele

farver <- c("firebrick", "salmon", "grey80", "lightblue", "steelblue")

bp <- barplot(andele,
              col  = farver,
              ylim = c(0, max(andele) * 1.2),
              ylab = "Andel af virksomheder (%)",
              main = "Hvordan ser du mulighederne for at låne penge\ntil din virksomhed?",
              sub  = paste0("Svar fra ", format(sum(antal), big.mark = "."), " af ", format(nrow(df), big.mark = "."),
                            " virksomheder. De ", sum(is.na(df$laan)), ", der svarede \"Ved ikke\", er ikke med."))
text(bp, andele, labels = paste0(andele, " %"), pos = 3)   # tal over søjlerne

# Andel der ser gode eller meget gode muligheder
sum(andele[c("Gode", "Meget gode")])


##############################################################################
# 2. Forklarende variable
##############################################################################

# En bank kigger på, om virksomheden kan betale lånet tilbage. Derfor vælger
# vi variable, der beskriver virksomhedens økonomi og størrelse:
#
#   soliditet : Soliditetsgrad 2020 (%) = egenkapital / balance.
#               Hvor stor en buffer virksomheden har, hvis det går dårligt.
#   afkast    : Afkastningsgrad 2020 (%) = resultat / aktiver.
#               Hvor god virksomheden er til at tjene penge.
#   ansatte   : virksomhedens størrelse (5 til 25.000 ansatte)
#   balance   : Balance 2020 = aktiver i alt (1.000 kr). Kan stilles som sikkerhed.
#               Inspiration: DI-analysen "Historisk nemt at låne penge" (2019).
#   branche   : industri, byggeri, transport eller øvrige

df$soliditet <- df[["Soliditetsgrad 2020 (%)"]]
df$afkast    <- df[["Afkastningsgrad 2020 (%)"]]
df$ansatte   <- df[["Antal ansatte Cvr-nr."]]
df$balance   <- df[["Balance 2020 (1.000 kr)"]]

# Branche ud fra de to første cifre i branchekoden (DB07/NACE):
# 10-33 = industri, 41-43 = byggeri, 49-53 = transport, resten = øvrige.
# Base R-tildeling med indeks: start med "Øvrige" og overskriv.
kode2 <- df[["Branchekode primær"]] %/% 10000   # 433410 -> 43
df$branche <- "Øvrige"
df$branche[kode2 >= 10 & kode2 <= 33] <- "Industri"
df$branche[kode2 >= 41 & kode2 <= 43] <- "Byggeri"
df$branche[kode2 >= 49 & kode2 <= 53] <- "Transport"
# Byggeri er reference (står først i levels), så de andre brancher sammenlignes
# med byggeri. Byggeri er en af de to største grupper (1.781 virksomheder), og
# det er den branche, der ser dårligst på sine lånemuligheder.
df$branche <- factor(df$branche,
                     levels = c("Byggeri", "Industri", "Transport", "Øvrige"))
table(df$branche)   # Byggeri er reference (den første level)

summary(df[, c("soliditet", "afkast", "ansatte", "balance")])

# Datasæt til modellen: kun rækker, hvor alle variable er udfyldt
vars <- c("laan", "soliditet", "afkast", "ansatte", "balance", "branche")
#?complete.cases
model_df <- df[complete.cases(df[, vars]), vars]
nrow(model_df)

# Antal ansatte og balance er meget skævt fordelt, så vi bruger log.
# Én enhed mere i log = ca. 2,7 gange så mange ansatte og 2,7 gange så stor en balance.
model_df$log_ansatte <- log(model_df$ansatte)
model_df$log_balance <- log(model_df$balance)

# De to måler begge størrelse og hænger tæt sammen (multikollinearitet)
cor(model_df$log_balance, model_df$log_ansatte)


##############################################################################
# Opgave 3.2 - Cumulative Link Model
##############################################################################

# Idéen bag modellen:
# Svaret Y har J = 5 kategorier. Vi modellerer de KUMULATIVE sandsynligheder
# P(Y <= j), altså sandsynligheden for at svare kategori j eller dårligere:
#
#   logit P(Y <= j) = theta_j - (b1*soliditet + b2*afkast + b3*log_ansatte
#                                + b4*log_balance + branche-dummies)
#
#   theta_j : tærskler (cutpoints), én pr. skillelinje mellem kategorierne,
#             altså J - 1 = 4 stk. De ligger i stigende rækkefølge.
#   b       : én fælles hældning pr. variabel, den samme ved alle tærskler.
#             Det er antagelsen om PROPORTIONAL ODDS: en variabel skubber
#             hele fordelingen op eller ned på samme måde ved hver tærskel.
#
# Man kan tænke på en skjult (latent) score for "hvor gode er lånemulighederne".
# Tærsklerne deler scoren op i de 5 svar, og b'erne flytter virksomheden
# op eller ned ad skalaen.
#
# Fortegn i ordinal-pakken: der står MINUS foran b, så POSITIV b betyder
# højere sandsynlighed for de GODE (høje) kategorier.

# Nulmodel: kun tærskler, ingen forklarende variable (til sammenligning)
m0 <- clm(laan ~ 1, data = model_df, link = "logit")
summary(m0)
# Vores model
m1 <- clm(laan ~ soliditet + afkast + log_ansatte + log_balance + branche,
          data = model_df, link = "logit")
summary(m1)

# Sådan læses summary(m1):
#   Coefficients : b for hver variabel. Positiv = bedre syn på lånemuligheder.
#                  p-værdi < 0,05 = signifikant forskellig fra 0.
#                  branche er en faktor -> dummies med Byggeri som reference.
#   Threshold coefficients : de 4 tærskler theta_j (fx "Neutrale|Gode").

# Odds ratio = exp(b). Eksempel med log_balance (b = 1,10):
#   Når log_balance stiger 1, stiger log-odds med 1,10.
#   Oddsene for et bedre svar ganges så med exp(1,10) = 3,01.
#   (log_balance stiger 1, når balancen bliver ca. 2,7 gange større.)
or <- exp(cbind(OR = coef(m1)[names(m1$beta)], confint(m1)))
round(or, 3)

# Er modellen bedre end ingenting? Likelihood ratio-test mod nulmodellen.
# Lille p-værdi = de forklarende variable forbedrer modellen.
anova(m0, m1)

# AIC: lavere er bedre (straffer for flere parametre, som justeret R²)
AIC(m0, m1)

# Test af proportional odds-antagelsen for hver variabel.
# Lille p-værdi = variablens effekt er ikke ens ved alle tærskler,
# og antagelsen holder dårligt for den variabel.
nominal_test(m1)

# Resultat af testen: lille p-værdi for log_ansatte (p < 0,001) og branche
# (p = 0,001). Deres effekt er altså ikke helt ens ved alle tærskler, så
# proportional odds holder ikke helt. Det nævnes som en begrænsning.
# log_balance får en tom række, fordi testmodellen ikke kan fittes for den
# variabel (tærsklerne bliver ikke stigende).

# Resultat (log-odds for at svare i en bedre kategori):
#   log_balance: når log_balance stiger 1, stiger log-odds med 1,10. Signifikant.
#   log_ansatte: når log_ansatte stiger 1, falder log-odds med 0,20. Signifikant.
#   soliditet:   når soliditeten stiger 1, stiger log-odds med 0,0004. Ikke signifikant.
#   afkast:      når afkastet stiger 1, stiger log-odds med 0,0003. Ikke signifikant.
#   branche:     Industri -0,02, Transport 0,05, Øvrige -0,10 i forhold til Byggeri.
#                Ingen af dem er signifikante.
# Balancen og antal ansatte måler begge størrelse (korrelation 0,86). Balancen
# forklarer mest, fordi aktiver kan stilles som sikkerhed (som i DI-analysen 2019).

# Forudsagte sandsynligheder for hvert svar for en virksomhed med lille, mellem
# og stor balance (2, 12,8 og 100 mio. kr.). De andre variable holdes på
# medianen, og branchen er Byggeri.
ny <- data.frame(soliditet   = median(model_df$soliditet),
                 afkast      = median(model_df$afkast),
                 log_ansatte = median(model_df$log_ansatte),
                 log_balance = log(c(2000, 12775, 100000)),   # i 1.000 kr
                 branche     = factor("Byggeri", levels = levels(model_df$branche)))
pred <- predict(m1, newdata = ny, type = "prob")$fit
rownames(pred) <- c("Balance 2 mio.", "Balance 12,8 mio.", "Balance 100 mio.")
round(100 * pred, 1)   # i procent; hver række summer til 100

# Hvor godt rammer modellen? Mest sandsynlige kategori mod det rigtige svar.
forudsagt <- predict(m1, type = "class")$fit
table(Rigtigt = model_df$laan, Forudsagt = forudsagt)
mean(as.character(forudsagt) == as.character(model_df$laan))   # andel ramt
max(prop.table(table(model_df$laan)))   # baseline: gæt altid den største kategori


##############################################################################
# Opgave 3.3 - Illustration af en forklarende variabel mod spørgsmålet
##############################################################################

# Vi illustrerer balancen, fordi den har størst effekt i modellen (OR 3,01).
# Balancen er et tal (i 1.000 kr), så den deles i fire grupper med cut():
# 0-5 mio., 5-20 mio., 20-100 mio. og over 100 mio. kr.

model_df$balancegruppe <- cut(model_df$balance,
                              breaks = c(0, 5000, 20000, 100000, Inf),
                              labels = c("0-5 mio.", "5-20 mio.", "20-100 mio.", "100+ mio."))
table(model_df$balancegruppe)

# Krydstabel: svarfordeling (rækker) i hver balancegruppe (kolonner)
kryds <- table(model_df$laan, model_df$balancegruppe)
kryds_pct <- round(100 * prop.table(kryds, margin = 2), 1)   # procent pr. gruppe
kryds_pct

# Likert-diagram (divergerende søjler): negative svar til venstre for 0,
# positive til højre, og Neutrale delt på midten (halvt til hver side).
p   <- kryds_pct                                     # procent pr. balancegruppe
neg <- -rbind(p["Neutrale", ] / 2, p["Dårlige", ], p["Meget dårlige", ])   # minus = til venstre
pos <-  rbind(p["Neutrale", ] / 2, p["Gode", ],    p["Meget gode", ])
farver_likert <- c("darkred", "darkorange", "grey70", "steelblue", "forestgreen")

par(mar = c(4, 8, 5, 1), las = 1)
barplot(neg, horiz = TRUE, col = farver_likert[3:1], border = "white",
        xlim = c(-70, 130), axes = FALSE,
        names.arg = paste(colnames(p), "kr."),
        main = "Hvordan ser du mulighederne for at låne penge?")
barplot(pos, horiz = TRUE, col = farver_likert[3:5], border = "white",
        add = TRUE, axes = FALSE, names.arg = rep("", 4))
mtext("Negative svar til venstre, positive til højre", side = 3, line = 0.5)
abline(v = 0, lwd = 2)                                                     # midterlinje
axis(1, at = seq(-50, 100, 25), labels = paste0(abs(seq(-50, 100, 25)), " %"))
y_pos <- (1:4) * 1.2 - 0.5                                                 # midten af hver søjle
text(colSums(pos) + 2, y_pos, paste0(round(p["Gode", ] + p["Meget gode", ]), " %"),
     pos = 4, font = 2)                                                    # andel positive
text(colSums(neg) - 2, y_pos, paste0(round(p["Dårlige", ] + p["Meget dårlige", ]), " %"),
     pos = 2, font = 2)                                                    # andel negative
par(xpd = TRUE)
legend("bottom", inset = c(0, -0.3), legend = niveauer, fill = farver_likert,
       horiz = TRUE, bty = "n", cex = 0.8, border = NA)
par(mar = c(5, 4, 4, 2), las = 0, xpd = FALSE)   # nulstil
