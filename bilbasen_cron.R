# =====================================================================
# OLA 5 opgave 2: automatisk hentning af Bilbasen til databasen bilbasen
# Køres af cron på serveren én gang i døgnet:
#   Rscript bilbasen_cron.R >> bilbasen.log 2>&1
#
# Ved hver kørsel:
#   1) henter søgesiderne fra Bilbasen med chromote (samme filter som OLA 4)
#   2) henter den seneste pris pr. bil fra databasen
#   3) sammenligner og indsætter:
#        a) nye biler      -> ny række i bil (+ evt. forhandler) og pris
#        b) ændrede priser -> ny række i pris, den gamle bevares
#        c) solgte biler   -> ny række i pris med sold = TRUE, intet slettes
# =====================================================================

suppressPackageStartupMessages({
  library(chromote)
  library(rvest)
  library(dplyr)
  library(stringr)
  library(DBI)
  library(RMariaDB)
})

# Skriver en linje med tidsstempel i loggen
log_besked <- function(...) {
  cat(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "|", ..., "\n")
}

log_besked("Start")
idag <- Sys.Date()

# ---------------------------------------------------------------------
# 1) Hent søgesiderne
# ---------------------------------------------------------------------
# Samme filter som i OLA 4 (BMW, el, kontantpris, 2020 og frem, de 5 karrosserityper).
# sellertypes=dealer = kun forhandlere. Sidetallet sættes bag på i loopet (&page=1, &page=2 osv.)
bilbasen_url <- "https://www.bilbasen.dk/brugt/bil/bmw?cartype=stationcar&cartype=suv&cartype=cuv&cartype=sedan&cartype=hatchback&fuel=3&pricetype=Retail&sellertypes=dealer&yearfrom=2020&page="

browser <- ChromoteSession$new()   # usynlig Chrome-browser, så Bilbasen ser en almindelig besøgende

alle_biler <- data.frame()
for (i in 1:150) {                 # højst 150 sider; loopet stopper, når der ikke kommer nye biler
  browser$Page$navigate(str_c(bilbasen_url, i))
  Sys.sleep(5)                     # pause, så siden indlæses, og Bilbasen ikke belastes

  side_html <- browser$Runtime$evaluate("document.documentElement.outerHTML")$result$value
  bil_liste <- read_html(side_html) |> html_elements("article")
  if (length(bil_liste) == 0) break

  # Efter sidste side viser Bilbasen den samme side igen. Kommer der ingen nye carid'er, stopper vi.
  side_carid <- bil_liste |> html_element("a") |> html_attr("href") |> str_extract("\\d+$")
  if (i > 1 && all(side_carid %in% alle_biler$carid)) break

  for (bil in bil_liste) {
    bil_tekst <- html_text2(bil)
    bil_link  <- bil |> html_element("a") |> html_attr("href")
    bilens_attributter <- str_split(bil_tekst, "\n")[[1]]

    en_bil <- data.frame(
      carid = str_extract(bil_link, "\\d+$"),               # cifrene sidst i linket
      link  = bil_link,
      model = str_subset(bilens_attributter, "^BMW")[1],    # første linje der starter med "BMW"
      pris  = str_extract(bil_tekst, "[\\d.]+ kr"),         # fx "419.900 kr"
      km    = str_extract(bil_tekst, "[\\d.]+ km"),
      registrerings_dato = str_extract(bil_tekst, "\\d{1,2}/\\d{4}")
    )
    alle_biler <- bind_rows(alle_biler, en_bil)
  }
}
log_besked("Hentet", nrow(alle_biler), "bilkort fra", i - 1, "sider")

# Rensning som i OLA 4
koersel <- alle_biler |>
  filter(!is.na(carid), !str_detect(link, "klikxtra")) |>  # fjerner reklamer
  distinct(carid, .keep_all = TRUE) |>                        # fjerner dubletter
  mutate(
    carid = as.integer(carid),
    pris  = as.numeric(str_remove_all(pris, "\\D")),          # "419.900 kr" -> 419900
    km    = as.integer(str_remove_all(km, "\\D")),
    registrerings_aargang = as.integer(str_extract(registrerings_dato, "\\d{4}$")),
    link  = ifelse(str_detect(link, "^http"), link, str_c("https://www.bilbasen.dk", link)),
    model = word(model, 1, 2),                                # "BMW iX3 ..." -> "BMW iX3"
    model_kort = str_match(link, "/bmw/([^/]+)/")[, 2]        # fx "ix3" fra linket
  ) |>
  filter(!is.na(pris), pris < 999999)                         # fjerner pladsholderpriser

# Sikkerhed: hvis Bilbasen blokerer os, kommer der næsten ingen biler.
# Så stopper scriptet, ellers ville alle biler blive markeret som solgt.
if (nrow(koersel) < 200) {
  log_besked("FEJL: kun", nrow(koersel), "biler hentet. Intet skrevet til databasen.")
  quit(status = 1)
}

# ---------------------------------------------------------------------
# 2) Forbind til databasen og hent seneste status pr. bil
# ---------------------------------------------------------------------
# Brugernavn og kode læses fra ~/.my.cnf, så koden ikke står i scriptet eller på GitHub
forbindelse <- dbConnect(MariaDB(), dbname = "bilbasen",
                         default.file = path.expand("~/.my.cnf"), group = "client")

# Den seneste række i pris for hver bil (højeste pris_id = nyeste observation)
seneste <- dbGetQuery(forbindelse, "
  SELECT p.carid, p.pris, p.sold
  FROM pris p
  WHERE p.pris_id = (SELECT MAX(p2.pris_id) FROM pris p2 WHERE p2.carid = p.carid)")

kendte_biler <- dbGetQuery(forbindelse, "SELECT carid FROM bil")
aktive <- seneste |> filter(sold == 0)                       # biler der var til salg sidst

# ---------------------------------------------------------------------
# 3) Sammenlign
# ---------------------------------------------------------------------
# a) Nye: på Bilbasen nu, men ikke i databasen
nye <- koersel |> anti_join(kendte_biler, by = "carid")

# b) Ændrede: til salg både før og nu, men med en anden pris
aendrede <- koersel |>
  inner_join(aktive, by = "carid", suffix = c("", "_foer")) |>
  filter(pris != pris_foer)

# c) Solgte: til salg sidst, men ikke på Bilbasen nu
solgte <- aktive |> anti_join(koersel, by = "carid")

log_besked("Nye:", nrow(nye), "| Ændrede:", nrow(aendrede), "| Solgte:", nrow(solgte))

# ---------------------------------------------------------------------
# 4) Forhandlere til nye biler
# ---------------------------------------------------------------------
# Kun nye biler kræver et besøg på bilens egen side, så det tager kort tid.
forhandlere <- dbGetQuery(forbindelse, "SELECT forhandler_id, forhandler_by, forhandler_cvr FROM forhandler")
nye$forhandler_id <- NA_integer_
nye_forhandlere <- data.frame()

for (j in seq_len(nrow(nye))) {
  bilside_tekst <- tryCatch({
    browser$Page$navigate(nye$link[j])
    Sys.sleep(5)
    html <- browser$Runtime$evaluate("document.documentElement.outerHTML")$result$value
    read_html(html) |> html_element('[data-e2e="vip-section-dealer-info"]') |> html_text2()
  }, error = function(fejl) NA)

  if (is.na(bilside_tekst)) next                 # ingen forhandlerboks = privat sælger, springes over (GDPR)
  cvr <- str_extract(bilside_tekst, "\\d{8}")    # 8 cifre i træk = CVR
  if (is.na(cvr)) next

  linjer   <- str_trim(str_split(bilside_tekst, "\n")[[1]])
  linjer   <- linjer[linjer != ""]
  navn     <- linjer[1]
  adresse  <- str_subset(linjer, ", \\d{4} ")[1]           # fx "Jyllandsgade 26, 9000 Aalborg"
  bynavn   <- str_remove(adresse, ".*, \\d{4} ")          # alt efter postnummeret: "Aalborg"

  # Kendt forhandler? Kæder deler CVR, så vi matcher på CVR + by
  match_id <- forhandlere$forhandler_id[which(forhandlere$forhandler_cvr == cvr &
                                                forhandlere$forhandler_by == bynavn)]
  if (length(match_id) == 0) {
    ny_id <- max(forhandlere$forhandler_id) + 1L
    ny_forhandler <- data.frame(forhandler_id = ny_id, forhandler_navn = navn,
                                forhandler_adresse = adresse, forhandler_by = bynavn,
                                forhandler_landsdel = NA, forhandler_cvr = cvr)
    nye_forhandlere <- bind_rows(nye_forhandlere, ny_forhandler)
    forhandlere <- bind_rows(forhandlere, ny_forhandler[, c("forhandler_id", "forhandler_by", "forhandler_cvr")])
    match_id <- ny_id
  }
  nye$forhandler_id[j] <- match_id[1]
}
browser$close()

nye <- nye |> filter(!is.na(forhandler_id))      # kun forhandlerbiler, som i OLA 4

# ---------------------------------------------------------------------
# 5) Skriv til databasen (forhandler -> bil -> pris, pga. fremmednøglerne)
# ---------------------------------------------------------------------
if (nrow(nye_forhandlere) > 0) dbAppendTable(forbindelse, "forhandler", nye_forhandlere)

if (nrow(nye) > 0) {
  dbAppendTable(forbindelse, "bil",
                nye |> select(carid, model, model_kort, registrerings_aargang, km, link, forhandler_id))
}

nye_priser <- bind_rows(
  nye      |> transmute(carid, pris, scrapedate = idag, sold = 0L),
  aendrede |> transmute(carid, pris, scrapedate = idag, sold = 0L),
  solgte   |> transmute(carid, pris, scrapedate = idag, sold = 1L)   # sidste kendte pris, 1 = solgt
)
if (nrow(nye_priser) > 0) dbAppendTable(forbindelse, "pris", nye_priser)

log_besked("Indsat:", nrow(nye_forhandlere), "forhandlere,", nrow(nye), "biler,", nrow(nye_priser), "priser")
dbDisconnect(forbindelse)
log_besked("Slut")
