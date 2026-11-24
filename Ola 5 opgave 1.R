# =====================================================================
# OLA 5 opgave 1: Fra afstandsmåling til registreret person
# Sensor: HC-SR04 på en ESP8266 (koetaeller_sensor.ino)
# Hver måling sendes til plumber-API'et på EC2 og gemmes i MySQL
# (database rdb, tabel measurements). Her hentes målingerne og
# oversættes til personer med en simpel tærskel-algoritme.
# =====================================================================

library(jsonlite)

# ---------------------------------------------------------------------
# 1) Hent målingerne fra databasen
# ---------------------------------------------------------------------
# API'ets /data-endpoint på serveren sender alle målinger fra MySQL
# (database rdb, tabel measurements) tilbage som JSON.
# R læser dem direkte fra adressen.
maalinger <- fromJSON("http://56.228.134.163:8001/data?limit=100000")

# ---------------------------------------------------------------------
# 2) Rens data
# ---------------------------------------------------------------------
# location er sensorens chip-id. De to første rækker var testrækker.
maalinger <- maalinger[maalinger$location == 6148229, ]

# measured_at er millisekunder siden 1970 -> klokkeslæt
# (30/11 og 1/12 er gemt i CSV på ESP'en og lagt i databasen bagefter)
maalinger$tid <- as.POSIXct(maalinger$measured_at / 1000,
                            origin = "1970-01-01", tz = "Europe/Copenhagen")

# Sensoren sender -1, når der ikke kommer noget ekko -> NA
maalinger$afstand <- ifelse(maalinger$distance_cm < 0, NA, maalinger$distance_cm)

nrow(maalinger)                 # antal målinger
sum(is.na(maalinger$afstand))   # målinger uden ekko

# ---------------------------------------------------------------------
# 3) Del målingerne op i perioder (en pause på over 60 sek = ny periode)
# ---------------------------------------------------------------------
pause <- c(0, diff(as.numeric(maalinger$tid)))
maalinger$periode <- cumsum(pause > 60) + 1
table(maalinger$periode)

# ---------------------------------------------------------------------
# 4) Algoritmen: fra måling til person
# ---------------------------------------------------------------------
# Trin 1: baggrund = medianen af målingerne (det sensoren ser, når ingen er der)
# Trin 2: "nogen foran" = afstand under 70 % af baggrunden
# Trin 3: målinger foran med under max_hul sek imellem = samme person
# Trin 4: en person skal ses i mindst min_n målinger (fjerner enkelte fejlmålinger)
tael_personer <- function(afstand, tid, andel = 0.7, min_n = 2, max_hul = 1.5) {
  baggrund <- median(afstand, na.rm = TRUE)
  graense  <- andel * baggrund
  
  foran <- !is.na(afstand) & afstand < graense
  nr_foran <- which(foran)
  if (length(nr_foran) == 0) return(NULL)
  
  # Ny person, når der er gået mere end max_hul sek siden sidste måling foran
  ny_person <- c(TRUE, diff(as.numeric(tid[nr_foran])) > max_hul)
  person_nr <- cumsum(ny_person)
  
  personer <- data.frame(
    person   = unique(person_nr),
    start    = tid[nr_foran][ny_person],
    antal    = as.vector(table(person_nr)),
    min_cm   = as.vector(tapply(afstand[nr_foran], person_nr, min))
  )
  personer <- personer[personer$antal >= min_n, ]
  personer$person <- seq_len(nrow(personer))
  attr(personer, "baggrund") <- baggrund
  attr(personer, "graense")  <- graense
  personer
}

# ---------------------------------------------------------------------
# 5) Kør algoritmen på hver periode
# ---------------------------------------------------------------------
resultat <- data.frame()
for (p in unique(maalinger$periode)) {
  d <- maalinger[maalinger$periode == p, ]
  personer <- tael_personer(d$afstand, d$tid)
  resultat <- rbind(resultat, data.frame(
    periode  = p,
    fra      = format(min(d$tid), "%H:%M"),
    til      = format(max(d$tid), "%H:%M"),
    maalinger = nrow(d),
    baggrund = round(median(d$afstand, na.rm = TRUE)),
    personer = ifelse(is.null(personer), 0, nrow(personer))
  ))
}
resultat

# ---------------------------------------------------------------------
# 6) 1:1-testen i Café Bording 1/12 (periode 7): graf med de talte personer
# ---------------------------------------------------------------------
test <- maalinger[maalinger$periode == 7, ]
personer_test <- tael_personer(test$afstand, test$tid)
personer_test

png("figur_1.1_kundetaeller.png", width = 1000, height = 500)
plot(test$tid, test$afstand, type = "l", col = "grey50",
     ylim = c(0, 200), xlab = "Tidspunkt", ylab = "Afstand (cm)",
     main = paste("Afstandssensoren registrerer", nrow(personer_test), "personer"))
abline(h = attr(personer_test, "baggrund"), lty = 2)              # baggrund
abline(h = attr(personer_test, "graense"), col = "red", lty = 2)  # grænse
points(personer_test$start, personer_test$min_cm, pch = 19, col = "red")
legend("bottomright", c("Måling", "Baggrund", "Grænse (70 % af baggrund)", "Registreret person"),
       col = c("grey50", "black", "red", "red"), lty = c(1, 2, 2, NA), pch = c(NA, NA, NA, 19))
dev.off()
