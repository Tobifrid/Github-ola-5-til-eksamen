-- =====================================================================
-- OLA 5 opgave 2: Bilbasen-databasen fra OLA 4 på AWS-serveren (MySQL)
-- Bygger databasen og tabellerne. Data kommer bagefter fra
-- "opgave 2.2 insert.sql" (forhandlere, biler og priser fra scrapingen).
--
-- Kørsel på serveren:
--   sudo mysql < "OLA 5 opgave 2 database.sql"
--   sudo mysql bilbasen < "opgave 2.2 insert.sql"
--
-- Opbygning:
--   forhandler 1 ── * bil 1 ── * pris
--   forhandler og bil = stamdata (ændrer sig sjældent)
--   pris              = variable data (ny række, når prisen ændrer sig)
-- =====================================================================

CREATE DATABASE IF NOT EXISTS bilbasen
  CHARACTER SET utf8mb4 COLLATE utf8mb4_danish_ci;  -- utf8mb4 så æ, ø og å gemmes korrekt
USE bilbasen;

-- Slet gamle tabeller, så scriptet kan køres igen
-- (pris først, fordi den peger på bil, og bil peger på forhandler)
DROP TABLE IF EXISTS pris;
DROP TABLE IF EXISTS bil;
DROP TABLE IF EXISTS forhandler;

-- Forhandleren. Eget id, fordi kæder (fx Ejner Hessel) deler CVR-nummer.
CREATE TABLE forhandler (
  forhandler_id       INT PRIMARY KEY,   -- primærnøgle: hver forhandler findes én gang
  forhandler_navn     VARCHAR(255),      -- VARCHAR = tekst med variabel længde (max antal tegn)
  forhandler_adresse  VARCHAR(255),
  forhandler_by       VARCHAR(100),
  forhandler_landsdel VARCHAR(100),
  forhandler_cvr      VARCHAR(8)         -- tekst, fordi man ikke regner med et CVR-nummer
);

-- Bilen. carid kommer fra Bilbasen og er primærnøgle.
CREATE TABLE bil (
  carid                 INT PRIMARY KEY,
  model                 VARCHAR(100),
  model_kort            VARCHAR(20),
  registrerings_aargang INT,
  km                    INT,
  link                  VARCHAR(500),
  forhandler_id         INT,             -- fremmednøgle: bilen skal høre til en forhandler der findes
  sold                  BOOLEAN DEFAULT FALSE,
  FOREIGN KEY (forhandler_id) REFERENCES forhandler(forhandler_id)
);

-- Prisen som tidsserie: en ny række, når en bil er ny, eller når prisen ændrer sig.
CREATE TABLE pris (
  pris_id    INT AUTO_INCREMENT PRIMARY KEY,  -- MySQL tildeler selv nummeret
  carid      INT,                             -- fremmednøgle til bil
  pris       INT,
  scrapedate DATE,                            -- hvornår prisen blev hentet
  sold       BOOLEAN DEFAULT FALSE,           -- om bilen var solgt ved denne scraping
  FOREIGN KEY (carid) REFERENCES bil(carid)
);

-- Bruger til R/RStudio, så man ikke arbejder som root.
-- Skift adgangskoden før kørsel, og skriv den ikke på GitHub.
-- Findes brugeren allerede, sker der ikke noget med den.
CREATE USER IF NOT EXISTS 'tobias'@'localhost' IDENTIFIED BY 'SKIFT_MIG';
GRANT SELECT, INSERT, UPDATE, DELETE ON bilbasen.* TO 'tobias'@'localhost';
FLUSH PRIVILEGES;

-- ---------------------------------------------------------------------
-- Tjek efter insert (kør i mysql):
-- ---------------------------------------------------------------------
-- SELECT COUNT(*) FROM forhandler;
-- SELECT COUNT(*) FROM bil;
-- SELECT COUNT(*) FROM pris;
--
-- Samme bil ved to scrapedatoer (to tidsstempler):
-- SELECT b.carid, b.model, f.forhandler_navn, p.pris, p.scrapedate
-- FROM pris p
-- JOIN bil b        ON p.carid = b.carid
-- JOIN forhandler f ON b.forhandler_id = f.forhandler_id
-- WHERE p.carid IN (SELECT carid FROM pris
--                   GROUP BY carid
--                   HAVING COUNT(DISTINCT scrapedate) >= 2)
-- ORDER BY b.carid, p.scrapedate
-- LIMIT 20;
