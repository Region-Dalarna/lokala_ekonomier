# Julspecial: filen jul.R laddas om den finns (julspecial.R fungerar också), annars görs julspecial() till en tom
# funktion så att appen startar ändå. Ta bort de här raderna (och raden julspecial(...) i ui.R) när julen är över.
jul_fil <- Filter(file.exists, c("jul.R", "julspecial.R"))[1]
if (!is.na(jul_fil)) {
  source(jul_fil, encoding = "UTF-8")
} else {
  message("jul.R hittades inte i ", getwd(), ": julspecialen visas inte.")
  julspecial <- function(...) NULL
}

# Fliken Skapa område (rita eget område och hämta som GeoPackage). Kräver leaflet.extras.
source("skapa_omrade.R", encoding = "UTF-8")

## Globala inställningar för Shinyappen: lokala_ekonomier

# Ladda nödvändiga paket
library(shiny)
library(shinyjs)
library(shinyWidgets)
library(DT)
library(leaflet)
library(ggiraph)
library(dplyr)
library(tidyr)
library(readr)
library(ggplot2)
library(rdshinyappar)

options(shiny.sanitize.errors = TRUE)
# Aldrig exponentform (1e+05) på axlar eller i tabeller
options(scipen = 999)

# Färgpalett från stilmallen regiondalarna.css (grafiska manualens blå färgvektor).
# Röd används bara som varning eller status, så den finns inte i diagrammen.
rd_farg <- list(
  primar = "#158daf",      # --rd-primary, huvudfärg i diagram
  primar_mork = "#0f7090", # --rd-primary-dark
  accent = "#54a1bd",      # --rd-accent
  ljus = "#8edded",        # --rd-blue-light
  bla_djup = "#0074a2",    # --rd-blue-deep, markerar valt distrikt
  gra_mork = "#424242",    # --rd-gray-dark
  gra = "#969696",         # --rd-gray
  mark = "#d9ecf3",        # ljus accentton för markerad rad
  kvinnor = "#e2a855",     # rgb(226, 168, 85), kvinnor i staplar och linjer
  man = "#459079"          # rgb(69, 144, 121), män i staplar och linjer
)

# Flikfärger: en palett per flik, hämtade ur Region Dalarnas grafiska profil (blå, grön, gul, grå).
# Röd används bara som varning och finns därför inte med. Samma nycklar som rd_farg, så att diagrammen
# byter färg utan annan kod. Könsfärgerna (kvinnor/män) och grå är desamma på alla flikar.
# primar_mork är bara en andra ton när ett diagram behöver två serier (valt/jämför, inflyttade/födda).
# Färgerna i ui.R (CSS) måste ha samma hex-koder som här.
#   Blå #158daf, Ljusblå 1 #8edded, Ljusblå 2 #b6f0fd | Grön #178571, Ljusgrön 1 #93cec1, Ljusgrön 2 #c5e9e2
#   Gul #ffd378, Ljusgul 1 #ffec9f, Ljusgul 2 #fff5cc, Mörkgul #e2a855 | Grå #969696, Ljusgrå 1 #e6e6e6, Ljusgrå 2 #f1f1f1
rd_paletter <- list(
  "Översikt" = rd_farg,                                   # blå (som tidigare)
  "Befolkning" = modifyList(rd_farg, list(                # mörkblå
    primar = "#00577b", primar_mork = "#158daf", accent = "#8edded", ljus = "#b6f0fd",
    bla_djup = "#00577b", mark = "#e0edf3")),
  "Arbetsmarknad och näringsliv" = modifyList(rd_farg, list(   # mörkgrön
    primar = "#0e5a4c", primar_mork = "#178571", accent = "#93cec1", ljus = "#c5e9e2",
    bla_djup = "#0e5a4c", mark = "#e3f3f1")),
  "Inkomst och konsumtion" = modifyList(rd_farg, list(    # ljusgrön
    primar = "#93cec1", primar_mork = "#178571", accent = "#c5e9e2", ljus = "#c5e9e2",
    bla_djup = "#178571", mark = "#eef8f6")),
  "Bilinnehav" = modifyList(rd_farg, list(                # ljusblå
    primar = "#8edded", primar_mork = "#158daf", accent = "#b6f0fd", ljus = "#b6f0fd",
    bla_djup = "#158daf", mark = "#e3f7fc")),
  "Jämför områden" = modifyList(rd_farg, list(            # grå
    primar = "#969696", primar_mork = "#424242", accent = "#e6e6e6", ljus = "#e6e6e6",
    bla_djup = "#424242", mark = "#f1f1f1"))
)
rd_paletter[["Om"]] <- rd_farg   # standardblå

rd_palett <- function(flik = NULL) {
  if (is.null(flik) || !flik %in% names(rd_paletter)) return(rd_farg)
  rd_paletter[[flik]]
}

#============================================================================
# DEL 1: Tabeller (kontrakt, validering, inläsning, exempeldata)
#============================================================================
## Fem tabeller: inkomst, hushall_inkomst, ekonomisk_standard,
## sysselsattning_alder och sysselsattning_kon.
## Här finns kontrakt, validering, inläsning, exempeldata och hjälpfunktioner.
## Tabellerna förutsätts redan vara röjandegranskade. Appen granskar inget själv.

`%||%` <- function(a, b) if (is.null(a)) b else a

# nyckel = kolumner som identifierar en rad. matt = mått (NULL = alla övriga kolumner).
# antal  = mått som inte får vara negativa (inkomstmått kan vara negativa).
tabellkontrakt <- list(
  inkomst = list(
    nyckel = c("ar", "omrade", "kon", "aldersgrupp"),
    text = c("kon", "aldersgrupp"),
    matt = c("antal_ind", "median_ink", "medel_ink"),
    antal = "antal_ind"
  ),
  hushall_inkomst = list(
    nyckel = c("ar", "omrade"), text = character(),
    matt = c("antal_hus", "medel_ink", "median_ink"),
    antal = "antal_hus"
  ),
  ekonomisk_standard = list(
    nyckel = c("ar", "omrade", "kvartil_ink"), text = "kvartil_ink",
    matt = c("antal_hus", "tot_hus", "andel"),
    antal = c("antal_hus", "tot_hus")
  ),
  sysselsattning_alder = list(
    nyckel = c("ar", "omrade", "block", "rad"), text = c("block", "rad"),
    matt = NULL, antal = NULL
  ),
  sysselsattning_kon = list(
    nyckel = c("ar", "omrade", "block", "rad"), text = c("block", "rad"),
    matt = c("man", "kvinnor"), antal = NULL
  ),
  # Befolkning och flytt över flera år per distrikt (längre serie än flytt_sum). Kolumner:
  # ar, omrade, man, kvinnor (befolkning räknas ut), inflyttad, utflyttad.
  flytt_serie_ar = list(
    nyckel = c("ar", "omrade"), text = character(), matt = "befolkning",
    # Antal som inte får vara negativa. Flyttnetto, födelsenetto och befolkningsförändring kan vara negativa.
    antal = c("befolkning", "man", "kvinnor", "inflyttad", "utflyttad", "kvarboende", "fodda", "doda")
  ),
  # De största pendlingsriktningarna ut från distriktet: en rad per år, distrikt och rang (1 = störst).
  # Kolumner som känns igen: rang, kommun (kod eller namn), antal. Se forbered_riktning().
  riktning_storst_pendling = list(
    nyckel = c("ar", "omrade", "rang"), text = character(), matt = "antal", antal = "antal"
  ),
  # Pendling per distrikt, år och kön (bred tabell). Kolumner som används: borarbetar,
  # inpendling, utpendling samt dagbef och nattbef om de finns. Övriga kolumner (t.ex.
  # uppgift_arb_saknas) behålls men visas inte.
  # Personbilar i trafik per distrikt och år, en kolumn per drivmedel (personbilar_bensin m.fl.).
  bilar_distrikt = list(
    nyckel = c("ar", "omrade"), text = character(), matt = NULL, antal = NULL
  ),
  pendling = list(
    nyckel = c("ar", "omrade", "kon"), text = "kon", matt = NULL,
    antal = c("borarbetar", "inpendling", "utpendling", "dagbef", "nattbef", "uppgift_arb_saknas")
  )
)

# Nya, röjandegranskade tabeller. De ligger i ett eget kontrakt så att de flikar och
# nedladdningar som går igenom `tabellkontrakt` inte påverkas; tabellerna läses in och finns i appdata,
# men visas först när en flik byggs för dem. Mått = NULL betyder alla kolumner utom nyckel och flaggor.
tabellkontrakt_ny <- list(
  # Civilstånd per kön (en kolumn per civilstånd: ogift, gift, skild ...)
  flytt_civilstand = list(
    nyckel = c("ar", "omrade", "kon"), text = "kon", matt = NULL, antal = NULL
  ),
  # Sammanräknad förvärvsinkomst per åldersgrupp och kön
  sammanraknad_forv_inkomst = list(
    nyckel = c("ar", "omrade", "kon", "aldersgrupp"), text = c("kon", "aldersgrupp"),
    matt = NULL, antal = "antal_ind"
  ),
  # Antal hushåll per hushållsstorlek
  storlek_hushall = list(
    nyckel = c("ar", "omrade", "hushallsstorlek"), text = "hushallsstorlek",
    matt = "storlek_hushall", antal = "storlek_hushall"
  ),
  # Företag: arbetsställen per storleksklass, per näringsgren, samt handel och restaurang
  antal_anstallda = list(
    nyckel = c("ar", "omrade", "klass"), text = "klass",
    matt = "antal_arbetsstallen", antal = "antal_arbetsstallen"
  ),
  foretag_bransch = list(
    nyckel = c("ar", "omrade", "bransch"), text = "bransch",
    matt = c("antal_arbetsstallen", "anstallda"), antal = c("antal_arbetsstallen", "anstallda")
  ),
  handel = list(
    nyckel = c("ar", "omrade", "grupp"), text = "grupp",
    matt = c("antal_arbetsstallen", "anstallda", "omsattning_tkr"),
    antal = c("antal_arbetsstallen", "anstallda", "omsattning_tkr")
  ),
  # Konsumtionskostnader (Konsumentverket) kopplade på antal personer per åldersklass och hushåll
  konsumtion_ind = list(
    nyckel = c("ar", "omrade", "kon", "aldersgrupp"), text = c("kon", "aldersgrupp"),
    matt = NULL, antal = NULL
  ),
  konsumtion_hus = list(
    nyckel = c("ar", "omrade", "hushallsstorlek"), text = "hushallsstorlek",
    matt = NULL, antal = NULL
  )
)
alla_kontrakt <- c(tabellkontrakt, tabellkontrakt_ny)

# Flaggkolumner från röjandegranskningen: <mått>_dolt (varför värdet är dolt, då är måttet NA),
# <mått>_ovre (värdet är en övre gräns, "under x %") och rang_ok (får ingå i rangordning).
# De läses in men ligger utanför måtten och finns i appdata$flaggor (en data.frame per tabell
# med nyckelkolumnerna, så att de kan kopplas på med merge). Tabellerna i appdata är oförändrade.
# Etikett och färg för bortfallet (dolda värden sammanlagt) i diagram över rader
# Notis om avrundningen (röjandemetoden): visas på alla flikar, se även fliken Om.
avrund_not <- "Små antal är avrundade av hänsyn till röjandeskyddet. Se fliken Om för hur det påverkar siffrorna."
dolt_etikett <- "Dolda värden"
dolt_farg <- "#d9d9d9"
# Totalvyn: rader där bara ena könet är dolt. Radens summa kan inte visas, men det synliga könet
# kan redovisas som egen post så att bortfallet går ihop med könsvyn.
delvis_etikett <- "Rader med delvis dolt kön"
delvis_farg <- "#b5b5b5"
flaggkolumn <- function(namn) grepl("(_dolt|_ovre)$|^rang_ok$", namn)
hamta_flaggor <- function(tabell, data = appdata) data$flaggor[[tabell]]

#---- Hjälpfunktioner -----------------------------------------------------------

# Könsvärden i databasen är gemener (man, kvinnor, totalt); appen använder Män/Kvinnor/Totalt.
normalisera_kon <- function(x) {
  k <- tolower(trimws(as.character(x)))
  ut <- rep(NA_character_, length(k))
  ut[k %in% c("man", "män", "1")] <- "Män"
  ut[k %in% c("kvinnor", "kvinna", "2")] <- "Kvinnor"
  ut[k %in% c("totalt", "total")] <- "Totalt"
  ut
}

# Sortera text med tal först (0 år, 1-3 år, 18-24 år ...). Text utan tal hamnar sist.
sortera_naturligt <- function(x) {
  x <- unique(as.character(x))
  tal <- suppressWarnings(as.numeric(sub("^\\D*(\\d+).*$", "\\1", x)))
  okand_sist(x[order(is.na(tal), tal, x)])
}
# Kategorier som betyder "okänd" eller "uppgift saknas" läggs sist, i övrigt oförändrad ordning.
ar_okand <- function(x) grepl("^(okänd|okand|uppgift saknas|uppgift_saknas)", tolower(trimws(as.character(x))))
okand_sist <- function(x) { x <- as.character(x); x[order(ar_okand(x))] }

# Summa som förblir NA om alla värden saknas (saknat är inte noll).
summa_na <- function(x) if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE)
# Strikt summa för tabeller med dolda värden: NA om något värde är NA. En summa av de synliga delarna
# får inte visas som om den vore hela summan, och den skulle dessutom kunna avslöja ett dolt värde.
summa_strikt <- function(x) if (anyNA(x)) NA_real_ else sum(x)

radetiketter <- c(
  totalt = "Totalt", okand = "Okänd", uppgift_saknas = "Uppgift saknas",
  stat = "Stat", region = "Region", kommun = "Kommun",
  privat_naringsliv = "Privat sektor", offentliga_bolag = "Offentliga bolag"
)
# Civilstånd: ordning och etiketter för kolumnerna i flytt_civilstand
civil_etiketter <- c(ogift = "Ogift", gift = "Gift", registrerad_partner = "Registrerad partner",
                     skild = "Skild", skild_partner = "Skild partner", anka_ankling = "Änka/änkling",
                     efterlevande_partner = "Efterlevande partner", okand = "Okänd")
etikettera_rad <- function(x) {
  x <- as.character(x)
  ut <- unname(radetiketter[x])
  rest <- gsub("_", " ", x)
  ifelse(is.na(ut), paste0(toupper(substring(rest, 1, 1)), substring(rest, 2)), ut)
}

# pageLength 25 är standard (DT:s eget förval är 10); anges pageLength i anropet gäller det.
# Text som flaggar att uppgifterna är röjandegranskade. Visas i diagrammens bildtext (följer med när bilden
# laddas ner) och överst i Excel-filen, inte under tabellerna. Tabeller och bilder utan röjandegranskning (bilar) får den inte.
rojd_text <- "Uppgifterna är röjandegranskade: små värden är avrundade eller dolda."
rojd_bildtext <- "Uppgifterna är röjandegranskade; små värden är avrundade eller dolda"
rojd_rubrik <- function() NULL   # ingen text under tabellerna: sidfotens text gäller, och Excel-filen har flaggan överst

# Knappar för att ladda ner tabellen som CSV (semikolon, öppnas rätt i svenskt Excel) eller Excel.
# Talen exporteras som tal utan tusentalsavgränsare; dolda värden blir tomma celler.
# rubriker = fullständiga kolumnrubriker (för tabeller med dubbla rubrikrader, där bara den undre annars följer med)
dt_knappar <- function(rojd = TRUE, rubriker = NULL) {
  utval <- list(orthogonal = "export")
  if (!is.null(rubriker))
    utval$format <- list(header = DT::JS(sprintf(
      "function(data, idx) { var r = %s; return r[idx] || data; }",
      jsonlite::toJSON(unname(as.character(rubriker)), auto_unbox = FALSE))))
  fil <- if (rojd) "lokala_ekonomier_rojdgranskad" else "lokala_ekonomier"
  # En enda diskret knapp "Ladda ner" som fäller ut valet av format
  list(list(
    extend = "collection", text = "Ladda ner", className = "rd-ladda-ner",
    buttons = list(
      list(extend = "csv", text = "CSV", filename = fil, title = "", bom = TRUE,
           fieldSeparator = ";", exportOptions = utval),
      # messageBottom tomt: annars lägger Excel-exporten tabellens bildtext (röjandetexten under tabellen) längst ned
      c(list(extend = "excel", text = "Excel", filename = fil, title = "", messageBottom = "", exportOptions = utval),
        if (rojd) list(messageTop = rojd_text)))))
}

# Lägger valt distrikt i nedladdningsfilernas namn och överst i Excel-filen (CSV kan inte ha någon rubrikrad).
# Överst i Excel-filen står i ordning: distrikt, år och röjandetexten. Året läggs bara till om tabellen
# inte redan har en årskolumn eller årtal som kolumnrubriker (då visas året i själva tabellen).
# namn = NULL för tabeller som jämför distrikt (då läggs inget distrikt till).
fil_slug <- function(x) gsub("^_+|_+$", "", gsub("[^[:alnum:]]+", "_", x))
dt_med_omrade <- function(dt, namn = NULL, ar = NULL) {
  kn <- dt$x$options$buttons
  if (is.null(kn)) return(dt)
  namn <- if (length(namn) && !is.na(namn[1])) as.character(namn[1]) else NULL
  ar <- if (length(ar) && is.finite(suppressWarnings(as.numeric(ar[1])))) as.character(ar[1]) else NULL
  if (!is.null(ar)) {
    kolumner <- names(dt$x$data)
    # Utan kända kolumnnamn kan vi inte veta om året redan finns, så då utelämnas det hellre än att det riskerar bli fel
    if (is.null(kolumner) || any(grepl("^(år|ar)$|^(19|20)[0-9]{2}$", kolumner, ignore.case = TRUE))) ar <- NULL
  }
  if (is.null(namn) && is.null(ar)) return(dt)
  inledning <- paste(c(if (!is.null(namn)) paste0("Distrikt: ", namn), if (!is.null(ar)) paste0("År: ", ar)),
                     collapse = ". ")
  dt$x$options$buttons <- lapply(kn, function(k) {
    if (!is.null(k$buttons)) k$buttons <- lapply(k$buttons, function(b) {
      if (!is.null(namn)) b$filename <- paste0(b$filename, "_", fil_slug(namn))
      if (identical(b$extend, "excel"))
        b$messageTop <- paste0(inledning, if (!is.null(b$messageTop)) paste0(". ", b$messageTop))
      b
    })
    k
  })
  dt
}

dt_alt <- function(..., knappar = FALSE, rojd = FALSE, rubriker = NULL) {
  utg <- list(language = list(search = "Sök:", emptyTable = "Inga uppgifter", zeroRecords = "Inga träffar"),
              pageLength = 25)
  res <- modifyList(utg, list(...))
  if (knappar) {
    res$dom <- paste0("B", if (is.null(res$dom)) "lfrtip" else res$dom)
    res$buttons <- dt_knappar(rojd, rubriker)
  }
  res
}

# Tabell med mellanslag som tusentalsavgränsare och kommatecken som decimaltecken.
visa_tabell <- function(df, heltal = character(), procent = character(), rojd = TRUE, knappar = TRUE, ...) {
  knappar <- knappar && nrow(df) > 1   # tabeller med en enda rad (t.ex. en total) behöver ingen nedladdning
  dt <- DT::datatable(df, rownames = FALSE, colnames = gsub("_", " ", names(df)),
                      escape = TRUE, extensions = if (knappar) "Buttons" else list(),
                      caption = if (rojd) rojd_rubrik() else NULL,
                      options = dt_alt(knappar = knappar, rojd = rojd, ...))
  h <- intersect(heltal, names(df))
  p <- intersect(procent, names(df))
  if (length(h)) dt <- DT::formatRound(dt, h, digits = 0, mark = " ")
  if (length(p)) dt <- DT::formatPercentage(dt, p, digits = 1, dec.mark = ",")
  dt
}

# Som visa_tabell, men saknade (dolda) värden visas som "–" i stället för tomt, och talen sorteras som tal.
# Orsaken till att ett värde är dolt visas inte (röjandeskydd). Talkolumnerna anges i `heltal`.
visa_tabell_dold <- function(df, heltal = character(), decimaler = 0, rojd = TRUE, knappar = TRUE, ...) {
  knappar <- knappar && nrow(df) > 1   # tabeller med en enda rad (t.ex. en total) behöver ingen nedladdning
  h <- intersect(heltal, names(df))
  mall <- DT::JS("function(d, type, row) {",
                 "  if (d === null || d === undefined) return type === 'display' ? '\u2013' : null;",
                 "  if (type !== 'display') return d;",
                 sprintf("  return $.fn.dataTable.render.number(' ', ',', %d).display(d);", as.integer(decimaler)),
                 "}")
  extra <- list(...)
  defs <- lapply(match(h, names(df)) - 1L, function(i) list(targets = i, className = "dt-right", render = mall))
  extra$columnDefs <- c(extra$columnDefs, defs)
  DT::datatable(df, rownames = FALSE, colnames = gsub("_", " ", names(df)),
                escape = TRUE, extensions = if (knappar) "Buttons" else list(),
                caption = if (rojd) rojd_rubrik() else NULL,
                options = do.call(dt_alt, c(extra, list(knappar = knappar, rojd = rojd))))
}

# Svag bakgrund i kvinnors och mäns färger för könsuppdelade tabeller (som grupperad_tabell med gruppfarger).
#   kolumner  kolumner som heter Kvinnor eller Män (kön som kolumner): cellerna och rubriken färgas
#   radkol    kolumn med kön som radetikett (Kvinnor, Män, Totalt): hela raden färgas, Totalt lämnas utan färg
# Färgerna är halvgenomskinliga (rgba), så att t.ex. markering av valt år fortfarande syns under.
kon_bakgrund <- function(dt, kolumner = character(), radkol = NULL, markera_kol = NULL, markera_varde = NULL) {
  svag <- function(hex, a) { m <- grDevices::col2rgb(hex)[, 1]; sprintf("rgba(%d,%d,%d,%.2f)", m[1], m[2], m[3], a) }
  hex <- c(Kvinnor = rd_farg$kvinnor, Män = rd_farg$man)
  kol <- intersect(kolumner, names(hex))
  # markera_kol/markera_varde: raden där kolumnen markera_kol har värdet markera_varde (t.ex. valt år) får en
  # starkare ton av könets färg i stället för den vanliga markeringsfärgen
  for (k in kol) {
    dt <- if (!is.null(markera_kol) && length(markera_varde))
      DT::formatStyle(dt, k, valueColumns = markera_kol,
                      backgroundColor = DT::styleEqual(markera_varde, svag(hex[[k]], 0.45), default = svag(hex[[k]], 0.14)))
    else DT::formatStyle(dt, k, backgroundColor = svag(hex[[k]], 0.14))
  }
  if (length(kol)) {
    rub <- paste(sprintf("if (t === '%s') $(this).css('background-color', '%s');", kol, vapply(hex[kol], svag, "", a = 0.30)), collapse = " ")
    dt$x$options$headerCallback <- DT::JS(sprintf(
      "function(thead, data, start, end, display) { $(thead).find('th').each(function() { var t = $(this).text().trim(); %s }); }", rub))
  }
  if (!is.null(radkol) && radkol %in% names(dt$x$data))
    dt <- DT::formatStyle(dt, radkol, target = "row",
                          backgroundColor = DT::styleEqual(names(hex), vapply(hex, svag, "", a = 0.14)))
  dt
}

# Är Poppins installerat på maskinen som kör R? Då räknar diagrammen ut textens bredd med Poppins,
# så att etiketter inte överlappar. Annars används standardtypsnittet för måtten (webbläsaren ritar
# ändå Poppins, vilket är något bredare).
poppins_finns <- tryCatch(
  requireNamespace("systemfonts", quietly = TRUE) &&
    any(grepl("^Poppins", systemfonts::system_fonts()$family)),
  error = function(e) FALSE)
# Poppins för statiska diagram (bubbeldiagrammet ritas som bild i R, inte i webbläsaren, så typsnittet
# måste finnas för R). Ordning: 1) installerat på maskinen, 2) fontfil i appmappen
# (fonts/Poppins-Regular.ttf, ev. Poppins-Bold.ttf), 3) hämtas från Google Fonts (kräver internet).
# Returnerar typsnittsnamnet som diagrammet ska använda ("sans" om inget lyckas).
statisk_font <- local({
  klar <- NULL
  function() {
    if (!is.null(klar)) return(klar)
    klar <<- "sans"
    if (poppins_finns) {
      klar <<- "Poppins"
      # Standardenheten för bilder i Windows slår bara upp typsnitt i R:s egen Windows-lista
      # ("font family not found in Windows font database"). Därför: använd ragg om det finns
      # (läser systemets typsnitt direkt), annars registrera Poppins i Windows-listan.
      if (requireNamespace("ragg", quietly = TRUE)) {
        options(shiny.useragg = TRUE)
      } else if (.Platform$OS.type == "windows") {
        tryCatch(grDevices::windowsFonts(Poppins = grDevices::windowsFont("Poppins")),
                 error = function(e) { klar <<- "sans" })
      }
    } else if (requireNamespace("showtext", quietly = TRUE) && requireNamespace("sysfonts", quietly = TRUE)) {
      reg <- file.path("fonts", "Poppins-Regular.ttf")
      fet <- file.path("fonts", "Poppins-Bold.ttf")
      ok <- tryCatch({
        if (file.exists(reg)) {
          sysfonts::font_add("Poppins", regular = reg, bold = if (file.exists(fet)) fet else reg)
        } else {
          sysfonts::font_add_google("Poppins", "Poppins")
        }
        TRUE
      }, error = function(e) { message("Poppins kunde inte laddas för bubbeldiagrammet: ", conditionMessage(e)); FALSE })
      if (ok) {
        showtext::showtext_opts(dpi = 96)   # samma upplösning som renderPlot(res = 96)
        showtext::showtext_auto()
        klar <<- "Poppins"
      }
    }
    klar
  }
})
# Källtexten under diagram (caption) är lite mindre än övrig text (standard är 80 % av grundstorleken)
tema_app <- function() ggplot2::theme_minimal(base_size = 12, base_family = if (poppins_finns) "Poppins" else "") +
  ggplot2::theme(plot.caption = ggplot2::element_text(size = 8))
# girafe med Poppins som typsnitt när det finns (och när ggiraph-versionen har argumentet fonts)
girafe_alt <- function(...) {
  if (poppins_finns && "fonts" %in% names(formals(girafe))) {
    girafe(..., fonts = list(sans = "Poppins"))
  } else girafe(...)
}

#---- Validering ----------------------------------------------------------------

validera_tabell <- function(df, namn, giltiga_omraden = NULL) {
  k <- alla_kontrakt[[namn]]
  fel <- function(text) stop(sprintf("%s: %s", namn, text), call. = FALSE)
  if (!is.data.frame(df)) fel("är ingen data.frame")
  matt <- if (is.null(k$matt)) setdiff(names(df), k$nyckel) else k$matt
  saknas <- setdiff(c(k$nyckel, matt), names(df))
  if (length(saknas)) fel(paste("saknar kolumner:", paste(saknas, collapse = ", ")))
  if (length(matt) < 1) fel("saknar mått")
  if (!is.character(df$omrade) || any(!nzchar(df$omrade), na.rm = TRUE)) {
    fel("omrade måste vara text utan tomma värden")
  }
  na_kol <- k$nyckel[vapply(df[k$nyckel], anyNA, logical(1))]
  if (length(na_kol)) fel(paste("saknade värden i nyckelkolumner:", paste(na_kol, collapse = ", ")))
  if (anyDuplicated(df[k$nyckel])) fel("dubbla nycklar")
  if (!is.numeric(df$ar) || any(!is.finite(df$ar)) || any(df$ar != trunc(df$ar))) {
    fel("ogiltiga år")
  }
  if (!all(vapply(df[matt], is.numeric, logical(1)))) fel("måtten måste vara numeriska")
  varden <- unlist(df[matt], use.names = FALSE)
  if (any(!is.finite(varden) & !is.na(varden))) fel("oändliga mått")
  antal <- intersect(if (is.null(k$antal)) matt else k$antal, matt)
  if (any(unlist(df[antal], use.names = FALSE) < 0, na.rm = TRUE)) fel("negativa antal")
  if ("andel" %in% matt && any(df$andel < 0 | df$andel > 1, na.rm = TRUE)) {
    fel("andel utanför 0–1")
  }
  if ("kon" %in% names(df) && !all(df$kon %in% c("Kvinnor", "Män", "Totalt"))) {
    fel("okända könsvärden")
  }
  if (!is.null(giltiga_omraden) && any(!df$omrade %in% c(giltiga_omraden, "(alla)"))) {
    fel("innehåller områden som saknas i omraden")
  }
  invisible(df)
}

validera_tabeller <- function(data) {
  for (namn in names(alla_kontrakt)) {
    df <- data[[namn]]
    if (is.null(df)) next
    validera_tabell(df, namn, data$omraden$omrade)
  }
  invisible(data)
}

#---- Inläsning ur databasen ----------------------------------------------------

till_tal <- function(x, kolumn, namn) {
  y <- suppressWarnings(as.numeric(x))
  if (anyNA(y) && !anyNA(x)) {
    stop(sprintf("%s: kolumnen %s innehåller värden som inte är tal", namn, kolumn),
         call. = FALSE)
  }
  y
}

# Gör om en tabell från databasen (gemena kolumnnamn) till appens kontrakt.
# Flytt över flera år: en rad per år och område. Befolkningen anges som kolumnerna man och
# kvinnor (befolkning = man + kvinnor räknas ut om kolumnen saknas). Inflyttade och utflyttade
# har ingen uppdelning på kön. Böjningsformer av kolumnnamnen godtas. Har tabellen fler
# uppdelningar (t.ex. åldersgrupp) används raden för totalt om den finns, annars summeras den.
# Måtten i befolkningsserien (flytt_serie_ar). Namnen är utan å, ä och ö, som i databasen:
# fodda, doda, fodelsenetto (födda minus döda) och befolkningsforandring (födelsenetto + flyttnetto).
flytt_serie_matt <- c("man", "kvinnor", "inflyttad", "utflyttad", "flyttnetto",
                      "kvarboende", "fodda", "doda", "fodelsenetto", "befolkningsforandring")
forbered_flytt_serie <- function(df) {
  byt <- c(inflyttade = "inflyttad", utflyttade = "utflyttad", invanare = "befolkning",
           folkmangd = "befolkning", befolkning_totalt = "befolkning",
           män = "man", kvinna = "kvinnor")
  traff <- names(df) %in% names(byt)
  names(df)[traff] <- unname(byt[names(df)[traff]])
  if (!all(c("ar", "omrade") %in% names(df))) return(df)
  tal <- intersect(c("befolkning", flytt_serie_matt), names(df))
  for (kol in tal) df[[kol]] <- suppressWarnings(as.numeric(df[[kol]]))
  # Övriga textkolumner är extra uppdelningar. Raden för totalt används om den finns.
  extra <- setdiff(names(df)[vapply(df, function(x) is.character(x) || is.factor(x), logical(1))],
                   c("ar", "omrade", names(df)[flaggkolumn(names(df))]))
  for (e in extra) {
    v <- tolower(trimws(as.character(df[[e]])))
    tot <- v %in% c("totalt", "total", "alla", "samtliga", "summa", "totalt alla")
    if (any(tot)) df <- df[tot, , drop = FALSE]
  }
  if ("kon" %in% names(df)) df$kon <- NULL
  nyckel <- c("ar", "omrade")
  if (length(tal) && anyDuplicated(df[nyckel])) {
    df <- stats::aggregate(df[tal], df[nyckel], function(x) summa_strikt(x), na.action = stats::na.pass)
  }
  if (!"befolkning" %in% names(df) && all(c("man", "kvinnor") %in% names(df))) {
    df$befolkning <- df$man + df$kvinnor      # dolt man eller kvinnor ger dolt resultat (NA)
  }
  if (!"flyttnetto" %in% names(df) && all(c("inflyttad", "utflyttad") %in% names(df))) {
    df$flyttnetto <- df$inflyttad - df$utflyttad
  }
  df
}

# De största pendlingsriktningarna. Kolumnerna identifieras på namn:
#  - kommun: kod (fyra siffror) eller namn, t.ex. kommun, kommunkod, till_kommun, arbetskommun, riktning
#  - antal: antal, pendlare, utpendlare
#  - rang: rang, rank, plats (saknas den rangordnas raderna efter antal)
# Resultatet har kolumnerna ar, omrade, rang, kommunkod, kommunnamn och antal.
forbered_riktning <- function(df) {
  forst <- function(kandidater) { i <- kandidater[kandidater %in% names(df)]; if (length(i)) i[1] else NA_character_ }
  if (!"ar" %in% names(df)) return(df)
  # Saknas kolumn för distrikt gäller tabellen hela regionen: samma riktningar visas för alla
  # distrikt (markeras med omrade = "(alla)" och förklaras i kartkortet).
  if (!"omrade" %in% names(df)) df$omrade <- "(alla)"
  kol_kommun <- forst(c("kommunkod", "kommun_kod", "kommunkod_tx", "till_kommunkod", "arbkommunkod",
                        "kommun", "till_kommun", "tillkommun", "mal_kommun", "malkommun", "arbetskommun",
                        "arbkommun", "kommunnamn", "kommun_namn", "riktning", "destination", "mal"))
  if (is.na(kol_kommun)) {
    stop(sprintf("riktning_storst_pendling: hittar ingen kolumn för kommun. Kolumner i tabellen: %s",
                 paste(names(df), collapse = ", ")), call. = FALSE)
  }
  kol_namn <- forst(c("kommunnamn", "kommun_namn", "till_kommun", "arbetskommun", "namn"))
  kol_antal <- forst(c("antal", "pendlare", "utpendlare", "antal_pendlare", "antal_utpendlare", "utpendling"))
  kol_rang <- forst(c("rang", "rank", "plats", "ordning", "placering", "nr"))
  kol_kon <- forst("kon")
  if (!is.na(kol_kon)) {
    k <- normalisera_kon(df$kon)
    if (any(k %in% "Totalt")) df <- df[k %in% "Totalt" | is.na(k), , drop = FALSE]
  }
  rakna <- trimws(as.character(df[[kol_kommun]]))
  ar_kod <- all(grepl("^\\d{3,4}$", rakna[!is.na(rakna)]))
  ut <- data.frame(ar = df$ar, omrade = df$omrade,
                   kommunkod = if (ar_kod) sprintf("%04d", suppressWarnings(as.integer(rakna))) else NA_character_,
                   kommunnamn = if (ar_kod) {
                     if (!is.na(kol_namn) && kol_namn != kol_kommun) as.character(df[[kol_namn]]) else NA_character_
                   } else rakna,
                   antal = if (!is.na(kol_antal)) suppressWarnings(as.numeric(df[[kol_antal]])) else NA_real_,
                   stringsAsFactors = FALSE)
  ut$rang <- if (!is.na(kol_rang)) suppressWarnings(as.integer(df[[kol_rang]])) else NA_integer_
  if (anyNA(ut$rang)) {
    # Rangordna efter antal (störst först), annars efter radordning, inom år och distrikt
    ordn <- order(ut$ar, ut$omrade, -ifelse(is.na(ut$antal), -Inf, ut$antal))
    ut <- ut[ordn, , drop = FALSE]
    ut$rang <- stats::ave(seq_len(nrow(ut)), ut$ar, ut$omrade, FUN = seq_along)
  }
  ut[c("ar", "omrade", "rang", "kommunkod", "kommunnamn", "antal")]
}

normalisera_tabell <- function(df, namn) {
  k <- alla_kontrakt[[namn]]
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  names(df) <- tolower(names(df))
  flaggnamn <- names(df)[flaggkolumn(names(df))]   # flaggor följer med raderna tills de skiljs av sist
  if (namn == "flytt_serie_ar") df <- forbered_flytt_serie(df)
  if (namn == "riktning_storst_pendling") df <- forbered_riktning(df)
  saknas <- setdiff(k$nyckel, names(df))
  if (length(saknas)) {
    stop(sprintf("%s: saknar nyckelkolumner %s. Kolumner i tabellen: %s", namn,
                 paste(saknas, collapse = ", "), paste(names(df), collapse = ", ")),
         call. = FALSE)
  }
  df$ar <- as.integer(df$ar)
  df$omrade <- as.character(df$omrade)
  for (kol in intersect(k$text, names(df))) df[[kol]] <- as.character(df[[kol]])

  # Rader utan år eller område kan inte placeras och utelämnas.
  utan_plats <- is.na(df$ar) | is.na(df$omrade) | !nzchar(df$omrade)
  if (any(utan_plats)) {
    message(namn, ": ", sum(utan_plats), " rader utan år eller område utelämnas.")
    df <- df[!utan_plats, , drop = FALSE]
  }
  # Saknad textkategori (t.ex. kvartil, block, rad) blir egen kategori, inte borttappad.
  for (kol in setdiff(intersect(k$text, names(df)), "kon")) {
    n_na <- sum(is.na(df[[kol]]))
    if (n_na > 0) {
      message(namn, ": ", n_na, " rader med saknat värde i ", kol, " får kategorin 'Uppgift saknas'.")
      df[[kol]][is.na(df[[kol]])] <- "Uppgift saknas"
    }
  }

  if ("kon" %in% names(df)) {
    df$kon <- normalisera_kon(df$kon)
    n_na <- sum(is.na(df$kon))
    if (n_na > 0) {
      message(namn, ": ", n_na, " rader med okänt kön utelämnas.")
      df <- df[!is.na(df$kon), , drop = FALSE]
    }
  }
  if ("aldersgrupp" %in% names(df)) df$aldersgrupp[is.na(df$aldersgrupp)] <- "Uppgift saknas"

  if (namn == "ekonomisk_standard" && !"andel" %in% names(df) &&
      all(c("antal_hus", "tot_hus") %in% names(df))) {
    df$andel <- ifelse(df$tot_hus > 0, df$antal_hus / df$tot_hus, NA_real_)
  }
  matt <- if (is.null(k$matt)) setdiff(names(df), c(k$nyckel, flaggnamn)) else k$matt
  # Flytt över flera år: befolkning krävs, övriga flyttmått behålls om de finns
  if (namn == "flytt_serie_ar") {
    matt <- union("befolkning", intersect(flytt_serie_matt, names(df)))
  }
  saknas_matt <- setdiff(matt, names(df))
  if (length(saknas_matt)) {
    stop(sprintf("%s: saknar mått %s. Kolumner i tabellen: %s", namn,
                 paste(saknas_matt, collapse = ", "), paste(names(df), collapse = ", ")),
         call. = FALSE)
  }
  # Dubbla nycklar beror oftast på en extra kolumn som skiljer raderna åt (kön, typ, riktning).
  # Den tas annars bort tyst, så den namnges här.
  if (anyDuplicated(df[k$nyckel])) {
    extra <- setdiff(names(df), c(k$nyckel, matt, flaggnamn))
    d <- df[duplicated(df[k$nyckel]), k$nyckel, drop = FALSE][1, , drop = FALSE]
    stop(sprintf("%s: dubbla nycklar, t.ex. %s. Övriga kolumner i tabellen som kan skilja raderna åt: %s",
                 namn, paste(names(d), unlist(d), sep = "=", collapse = ", "),
                 if (length(extra)) paste(extra, collapse = ", ") else "inga"), call. = FALSE)
  }
  # Riktningstabellen behåller kommunkod och kommunnamn (text) utöver nyckel och mått
  behall <- if (namn == "riktning_storst_pendling") c("kommunkod", "kommunnamn") else character()
  fl <- df[c(k$nyckel, intersect(flaggnamn, names(df)))]
  df <- df[c(k$nyckel, behall, matt)]
  for (kol in matt) df[[kol]] <- till_tal(df[[kol]], kol, namn)
  # Flaggor: _dolt som text, _ovre och rang_ok som logiska (TRUE/FALSE kan komma som text eller 0/1)
  for (kol in setdiff(names(fl), k$nyckel)) {
    fl[[kol]] <- if (grepl("_dolt$", kol)) as.character(fl[[kol]]) else {
      v <- fl[[kol]]
      if (is.character(v)) v <- toupper(trimws(v)) %in% c("TRUE", "T", "1") else v <- as.logical(v)
      v
    }
  }
  attr(df, "flaggor") <- if (ncol(fl) > length(k$nyckel)) fl else NULL
  df
}

# `las` är en funktion(tabellnamn) som returnerar en data.frame.
# En tabell som inte går att läsa blir NULL och orsaken sparas; övriga läses ändå.
hamta_fem_tabeller <- function(las, inst) {
  tabeller <- list()
  flaggor <- list()
  fel <- character()
  for (namn in names(alla_kontrakt)) {
    resultat <- tryCatch({
      df <- normalisera_tabell(las(inst$tabeller[[namn]] %||% namn), namn)
      validera_tabell(df, namn)
      flaggor[namn] <- list(attr(df, "flaggor"))
      attr(df, "flaggor") <- NULL
      df
    }, error = function(e) {
      message("Tabellen ", namn, " kunde inte läsas: ", conditionMessage(e))
      fel[[namn]] <<- conditionMessage(e)
      NULL
    })
    tabeller[namn] <- list(resultat)
  }
  # Kommuntabellen för bilar ligger utanför kontraktet (ingen omrade-kolumn)
  tabeller["bilar_kommun"] <- list(tryCatch(
    forbered_bilar_kommun(las(inst$tabeller$bilar_kommun %||% "bilar_kommun")),
    error = function(e) {
      message("Tabellen bilar_kommun kunde inte läsas: ", conditionMessage(e))
      fel[["bilar_kommun"]] <<- conditionMessage(e)
      NULL
    }))
  list(tabeller = tabeller, fel = fel, flaggor = flaggor[!vapply(flaggor, is.null, logical(1))])
}

# Tabell med könen som kolumngrupper bredvid varandra: en rubrikrad med Kvinnor och Män (colspan)
# och under den delkolumnerna (t.ex. år), med samma rader för båda könen.
#  rader   : data.frame med radetiketter (en rad per tabellrad), t.ex. Mått eller Åldersgrupp
#  grupper : namngiven lista, ett data.frame per grupp (kön) med lika många rader som `rader`;
#            kolumnnamnen (t.ex. år) blir delkolumner och ska vara lika i alla grupper
#  markera : delkolumner som får markeringsfärg (t.ex. valt år)
#  fet_rad : c(kolumn, värde): rader där kolumnen har värdet visas med fet text (t.ex. Totalt)
# gruppfarger: valfri namngiven vektor (gruppnamn -> hexfärg). Gruppens kolumner får då en svag
# bakgrund av färgen (rubrik och celler), t.ex. kvinnors och mäns färger i könsuppdelade tabeller.
grupperad_tabell <- function(rader, grupper, decimaler = 0, markera = character(),
                             fet_rad = NULL, gruppfarger = NULL, rojd = TRUE, knappar = TRUE, ...) {
  svag <- function(hex, a) { m <- grDevices::col2rgb(hex)[, 1]; sprintf("rgba(%d,%d,%d,%.2f)", m[1], m[2], m[3], a) }
  knappar <- knappar && NROW(rader) > 1   # tabeller med en enda rad behöver ingen nedladdning
  delnamn <- names(grupper[[1]])
  vardekol <- unlist(lapply(names(grupper), function(g) paste(g, delnamn, sep = "||")))
  vard <- do.call(cbind, lapply(names(grupper), function(g) {
    x <- as.data.frame(grupper[[g]], check.names = FALSE)
    setNames(x, paste(g, names(x), sep = "||"))
  }))
  df <- cbind(as.data.frame(rader, check.names = FALSE, stringsAsFactors = FALSE), vard)
  n_rad <- ncol(as.data.frame(rader))
  starter <- n_rad + (seq_along(grupper) - 1) * length(delnamn)   # 0-baserade kolumner där en grupp börjar
  th <- htmltools::tags$th
  rubrik1 <- htmltools::tags$tr(
    lapply(names(rader), function(n) th(rowspan = 2, gsub("_", " ", n))),
    lapply(seq_along(grupper), function(i)
      th(colspan = length(delnamn), class = "dt-center grupp-start", names(grupper)[i],
         style = if (!is.null(gruppfarger) && names(grupper)[i] %in% names(gruppfarger))
           paste0("background-color:", svag(gruppfarger[[names(grupper)[i]]], 0.30)))))
  rubrik2 <- htmltools::tags$tr(
    lapply(seq_along(vardekol), function(i) {
      gn <- sub("\\|\\|.*$", "", vardekol[i])
      th(delnamn[(i - 1) %% length(delnamn) + 1],
         class = if ((i - 1) %% length(delnamn) == 0) "grupp-start" else NULL,
         style = if (!is.null(gruppfarger) && gn %in% names(gruppfarger))
           paste0("background-color:", svag(gruppfarger[[gn]], 0.30)))
    }))
  container <- htmltools::tags$table(class = "display", if (rojd) rojd_rubrik(), htmltools::tags$thead(rubrik1, rubrik2))
  # Fullständiga rubriker till nedladdningen (grupp + delkolumn, t.ex. "Kvinnor 2023"), annars följer bara den undre raden med
  hela_rubriker <- c(gsub("_", " ", names(as.data.frame(rader))),
                     vapply(seq_along(vardekol), function(i)
                       paste(sub("\\|\\|.*$", "", vardekol[i]), delnamn[(i - 1) %% length(delnamn) + 1]), character(1)))
  tillval <- dt_alt(knappar = knappar, rojd = rojd, rubriker = hela_rubriker, ...)
  # Talen formateras i webbläsaren: tusentalsavgränsare, decimalkomma och – för dolda (saknade) värden.
  mall <- DT::JS("function(d, type, row) {",
                 "  if (d === null || d === undefined) return type === 'display' ? '\u2013' : null;",
                 "  if (type !== 'display') return d;",
                 sprintf("  return $.fn.dataTable.render.number(' ', ',', %d).display(d);", as.integer(decimaler)),
                 "}")
  tillval$columnDefs <- list(list(className = "grupp-start", targets = as.list(starter)),
                             list(targets = as.list(n_rad - 1L + seq_along(vardekol)), className = "dt-right", render = mall))
  dt <- DT::datatable(df, container = container, rownames = FALSE, escape = TRUE,
                      extensions = if (knappar) "Buttons" else list(), options = tillval)
  if (!is.null(gruppfarger)) {
    for (gn in intersect(names(grupper), names(gruppfarger))) {
      dt <- DT::formatStyle(dt, vardekol[sub("\\|\\|.*$", "", vardekol) == gn],
                            backgroundColor = svag(gruppfarger[[gn]], 0.14))
    }
  }
  # Markering (t.ex. valt år): i könsuppdelade tabeller i gruppens egen färg (starkare), annars i markeringsfärgen
  for (k in vardekol[sub("^.*\\|\\|", "", vardekol) %in% markera]) {
    gn <- sub("\\|\\|.*$", "", k)
    farg <- if (!is.null(gruppfarger) && gn %in% names(gruppfarger)) svag(gruppfarger[[gn]], 0.45) else rd_farg$mark
    dt <- DT::formatStyle(dt, k, backgroundColor = farg)
  }
  if (!is.null(fet_rad)) {
    dt <- DT::formatStyle(dt, fet_rad[1], target = "row",
                          fontWeight = DT::styleEqual(fet_rad[2], "bold"))
  }
  dt
}

#---- Bilinnehav -----------------------------------------------------------------
# Drivmedel i tabellerna bilar_distrikt och bilar_kommun (kolumnerna heter personbilar_<nyckel>).
bilar_drivmedel <- c(bensin = "Bensin", diesel = "Diesel", etanol = "Etanol", gas = "Gas",
                     elhybrid = "Elhybrid", laddhybrid = "Laddhybrid", el = "El", ovriga = "Övriga")
bilar_kolumner <- paste0("personbilar_", names(bilar_drivmedel))
# Fossila drivmedel i grått, eldrivna i stilmallens blå toner
bilar_farger <- c(Bensin = "#424242", Diesel = "#969696", Etanol = "#c9c9c9", Gas = "#96cfc0",
                  Elhybrid = "#54a1bd", Laddhybrid = "#8edded", El = "#0f7090", Övriga = "#e6e6e6")
# Mått att jämföra (andel av alla personbilar, procent)
bilar_matt <- c("El (helt eldrivna)" = "el", "Laddbara (el och laddhybrid)" = "laddbara",
                "Elektrifierade (el, elhybrid och laddhybrid)" = "elektrifierade",
                "Bensin" = "bensin", "Diesel" = "diesel")
bilar_matt_kolumner <- list(el = "el", laddbara = c("el", "laddhybrid"),
                            elektrifierade = c("el", "elhybrid", "laddhybrid"),
                            bensin = "bensin", diesel = "diesel")

# Andel (procent) av alla personbilar för ett mått. Saknad total ger NA.
bilar_andel <- function(df, matt) {
  kol <- intersect(paste0("personbilar_", bilar_matt_kolumner[[matt]]), names(df))
  alla <- intersect(bilar_kolumner, names(df))
  tot <- rowSums(df[alla], na.rm = TRUE)
  ifelse(tot > 0, rowSums(df[kol], na.rm = TRUE) / tot * 100, NA_real_)
}

# Kommun för demodistrikten (två kommuner). För riktiga distrikt säger koden inget om kommunen;
# där hämtas kommunkoden ur kartans geometri (se hamta_appdata_db, kolumnen kommunkod i omraden).
kommun_for_distrikt <- function(omrade) {
  ifelse(grepl("^demo_\\d+$", omrade),
         ifelse(suppressWarnings(as.integer(sub("demo_", "", omrade))) <= 4, "Exempelkommun A", "Exempelkommun B"),
         NA_character_)
}

# Tabellen bilar_kommun har kommun (kod eller namn) i stället för omrade, så den ligger utanför
# tabellkontraktet och kontrolleras här. Kommunkolumnen kan också innehålla län och riket.
forbered_bilar_kommun <- function(df) {
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  names(df) <- tolower(names(df))
  if (!all(c("ar", "kommun") %in% names(df))) {
    stop(sprintf("bilar_kommun: saknar ar eller kommun. Kolumner i tabellen: %s",
                 paste(names(df), collapse = ", ")), call. = FALSE)
  }
  kol <- intersect(bilar_kolumner, names(df))
  if (!length(kol)) {
    stop(sprintf("bilar_kommun: hittar inga personbilar_-kolumner. Kolumner i tabellen: %s",
                 paste(names(df), collapse = ", ")), call. = FALSE)
  }
  df$ar <- as.integer(df$ar)
  df$kommun <- trimws(as.character(df$kommun))
  df <- df[!is.na(df$ar) & !is.na(df$kommun) & nzchar(df$kommun), , drop = FALSE]
  for (k in kol) df[[k]] <- till_tal(df[[k]], k, "bilar_kommun")
  if (anyDuplicated(df[c("ar", "kommun")])) {
    stop("bilar_kommun: dubbla rader för samma år och kommun.", call. = FALSE)
  }
  if (any(unlist(df[kol]) < 0, na.rm = TRUE)) stop("bilar_kommun: negativa antal.", call. = FALSE)
  df[c("ar", "kommun", kol)]
}

#---- Färger för näringsgrenar (ur Bransch_Gxx_farger.xlsx) ----------------------------
# 15 branschgrupper (G01–G15) plus Okänt. Flera näringsgrenar ingår i samma grupp (t.ex. B+C) och
# får då gruppens färg; den andra och följande näringsgrenen i en grupp får samma färg
# blandad med vitt, så att intilliggande staplar går att skilja åt.
bransch_grupper <- data.frame(
  brkod = c("G01", "G02", "G03", "G04", "G05", "G06", "G07", "G08", "G09", "G10", "G11", "G12", "G13", "G14", "G15", "G99"),
  br15kod = c("A", "B+C", "D+E", "F", "G", "H", "I", "J", "K", "L", "M+N", "O", "P", "Q", "R+S+T+U", "US"),
  bransch = c("Jord- och skogsbruk", "Tillverkning och utvinning", "Energi och miljö", "Bygg", "Handel",
              "Transport", "Hotell och restaurang", "IT och kommunikation", "Finans och försäkring", "Fastighet",
              "Företagstjänster", "Offentlig förvaltning", "Utbildning", "Vård och omsorg",
              "Kultur, fritid och nöje", "Okänt"),
  hex = c("#87f7b4", "#36e60a", "#10d0fa", "#eb12c8", "#f1fa86", "#366631", "#faff01", "#b1dfed",
          "#0000ff", "#ec9eed", "#94bf69", "#fcac34", "#8f0e25", "#f5370d", "#660080", "#ebe2e2"),
  stringsAsFactors = FALSE
)
# Näringsgrenens namn (SNI 2007-avdelning) -> grupp och plats i gruppen. Mönstren prövas i ordning;
# . står för å, ä och ö så att kodningen inte spelar roll.
bransch_regler <- data.frame(
  monster = c("ok.nd|ok.nt|^okant|uppgift saknas", "vattenf.rs.rjning|avfall", "f.rs.rjning av el|el, gas",
              "utvinning", "tillverkning", "jordbruk|skogsbruk", "bygg", "^handel", "transport", "hotell",
              "information|kommunikation", "finans", "^fastighetsverksamhet|^fastighet$", "juridik|ekonomi, vetenskap",
              "uthyrning", "offentlig", "^utbildning", "v.rd och omsorg", "kultur", "annan serviceverksamhet",
              "hush.ll", "internationella|ambassader"),
  brkod = c("G99", "G03", "G03", "G02", "G02", "G01", "G04", "G05", "G06", "G07", "G08", "G09", "G10", "G11",
            "G11", "G12", "G13", "G14", "G15", "G15", "G15", "G15"),
  medlem = c(1, 2, 1, 2, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 2, 1, 1, 1, 1, 2, 3, 4),
  stringsAsFactors = FALSE
)
# SNI-bokstav (A–U) -> grupp och plats, om näringsgrenarna anges med kod i stället för namn
bransch_bokstav <- data.frame(
  bokstav = LETTERS[1:21],
  brkod = c("G01", "G02", "G02", "G03", "G03", "G04", "G05", "G06", "G07", "G08", "G09", "G10", "G11", "G11",
            "G12", "G13", "G14", "G15", "G15", "G15", "G15"),
  medlem = c(1, 2, 1, 1, 2, 1, 1, 1, 1, 1, 1, 1, 1, 2, 1, 1, 1, 1, 2, 3, 4),
  stringsAsFactors = FALSE
)
# Färg för varje namn i `rader`; NA för namn som inte går att koppla till en grupp.
bransch_farg_for <- function(rader) {
  x <- tolower(trimws(as.character(rader)))
  grupp <- rep(NA_character_, length(x)); medlem <- rep(NA_real_, length(x))
  for (i in seq_along(x)) {
    if (is.na(x[i])) next
    if (grepl("^g\\d\\d$", x[i]) && toupper(x[i]) %in% bransch_grupper$brkod) {
      grupp[i] <- toupper(x[i]); medlem[i] <- 1; next
    }
    if (grepl("^[a-u]$", x[i])) {
      j <- match(toupper(x[i]), bransch_bokstav$bokstav)
      grupp[i] <- bransch_bokstav$brkod[j]; medlem[i] <- bransch_bokstav$medlem[j]; next
    }
    for (j in seq_len(nrow(bransch_regler))) {
      if (grepl(bransch_regler$monster[j], x[i], perl = FALSE)) {
        grupp[i] <- bransch_regler$brkod[j]; medlem[i] <- bransch_regler$medlem[j]; break
      }
    }
  }
  hex <- bransch_grupper$hex[match(grupp, bransch_grupper$brkod)]
  andel_vitt <- c(0, 0.35, 0.55, 0.7)[pmin(medlem, 4)]
  ut <- vapply(seq_along(hex), function(i) {
    if (is.na(hex[i])) return(NA_character_)
    rgb <- grDevices::col2rgb(hex[i])[, 1]
    m <- round(rgb + (255 - rgb) * andel_vitt[i])
    grDevices::rgb(m[1], m[2], m[3], maxColorValue = 255)
  }, character(1))
  setNames(ut, rader)
}

#---- Exempeldata -----------------------------------------------------------------

skapa_exempeltabeller <- function(omraden) {
  rutnat <- expand.grid(ar = 2020:2024, omrade = omraden$omrade, stringsAsFactors = FALSE)
  rutnat$i <- match(rutnat$omrade, omraden$omrade)
  rutnat$t <- rutnat$ar - 2020

  # Inkomst: som i riktiga data finns bara Kvinnor och Män, ingen totalrad.
  aldersgrupper <- c("0 år", "1-3 år", "4-6 år", "7-10 år", "11-14 år", "15-17 år",
                     "18-24 år", "25-50 år", "51-70 år", "71+ år")
  niva <- c(0.95, 0.95, 0.97, 0.98, 1.00, 1.02, 0.70, 1.00, 1.15, 0.85)
  inkomst <- merge(rutnat, expand.grid(kon = c("Kvinnor", "Män"), aldersgrupp = aldersgrupper,
                                       stringsAsFactors = FALSE))
  g <- match(inkomst$aldersgrupp, aldersgrupper)
  inkomst$antal_ind <- 15 + inkomst$i * 2 + g * 3 + inkomst$t
  inkomst$medel_ink <- round(190000 * niva[g] * (1 + 0.012 * inkomst$i + 0.025 * inkomst$t) *
                               ifelse(inkomst$kon == "Män", 1.08, 0.94))
  inkomst$median_ink <- round(inkomst$medel_ink * 0.92)
  inkomst <- inkomst[order(inkomst$ar, inkomst$omrade, inkomst$kon, g), ]
  inkomst <- inkomst[c("ar", "omrade", "kon", "aldersgrupp",
                       "antal_ind", "median_ink", "medel_ink")]

  # Hushållens disponibla inkomst
  hushall <- data.frame(ar = rutnat$ar, omrade = rutnat$omrade,
                        antal_hus = 300 + rutnat$i * 80 + rutnat$t * 4,
                        stringsAsFactors = FALSE)
  hushall$medel_ink <- round(330000 + rutnat$i * 7000 + rutnat$t * 11000, -2)
  hushall$median_ink <- round(hushall$medel_ink * 0.9, -2)

  # Ekonomisk standard: kvartilgränserna är rikets, så 25 % per kvartil = som riket.
  ek <- merge(rutnat, data.frame(kvartil_ink = paste("kvartil", 1:4), stringsAsFactors = FALSE))
  ek$q <- as.integer(sub("kvartil ", "", ek$kvartil_ink))
  ek$tot_hus <- 300 + ek$i * 80 + ek$t * 4
  ek$p <- c(0.31, 0.27, 0.23, 0.19)[ek$q] + (ek$q - 2.5) * 0.01 * (ek$i - 4.5)
  ek <- ek |>
    dplyr::group_by(ar, omrade) |>
    dplyr::mutate(antal_hus = round(tot_hus * p),
                  antal_hus = dplyr::if_else(q == 4L, tot_hus - sum(antal_hus[q < 4L]), antal_hus)) |>
    dplyr::ungroup() |>
    dplyr::arrange(ar, omrade, q) |>
    as.data.frame()
  ek$andel <- ek$antal_hus / ek$tot_hus
  ek <- ek[c("ar", "omrade", "kvartil_ink", "antal_hus", "tot_hus", "andel")]

  # Sysselsättning. Rader inom ett block är här delmängder av totalen i demonstrationen;
  # i riktiga data kan rader överlappa, så summera aldrig över rader.
  ageklasser <- c("16-24 år", "25-44 år", "45-65 år", "66+ år")
  rader <- rbind(
    data.frame(block = "naringsgren", rad = c(paste("Bransch", LETTERS[1:6]), "okand"),
               andel = c(.18, .22, .15, .20, .17, .06, .02), stringsAsFactors = FALSE),
    data.frame(block = "sektor",
               rad = c("stat", "region", "kommun", "privat_naringsliv", "offentliga_bolag", "uppgift_saknas"),
               andel = c(.05, .12, .28, .45, .06, .04), stringsAsFactors = FALSE),
    data.frame(block = "totalt", rad = "totalt", andel = 1, stringsAsFactors = FALSE)
  )
  lang <- merge(merge(rutnat, rader),
                data.frame(alder = ageklasser, vikt = c(.10, .38, .42, .10), stringsAsFactors = FALSE))
  lang$antal <- as.integer(round((360 + lang$i * 100 + lang$t * 5) * lang$vikt * lang$andel))
  syss_alder <- as.data.frame(tidyr::pivot_wider(
    lang[c("ar", "omrade", "block", "rad", "alder", "antal")],
    names_from = alder, values_from = antal
  ))
  syss_alder <- syss_alder[order(syss_alder$ar, syss_alder$omrade, syss_alder$block, syss_alder$rad),
                           c("ar", "omrade", "block", "rad", ageklasser)]
  rownames(syss_alder) <- NULL

  syss_kon <- syss_alder[c("ar", "omrade", "block", "rad")]
  tot <- rowSums(syss_alder[ageklasser])
  syss_kon$man <- as.integer(round(tot * 0.52))
  syss_kon$kvinnor <- as.integer(tot - syss_kon$man)

  # Längre serie för befolkning och flytt (2012-2024)
  serie <- expand.grid(ar = 2012:2024, omrade = omraden$omrade, stringsAsFactors = FALSE)
  si <- match(serie$omrade, omraden$omrade); st <- serie$ar - 2020
  tot_bef <- 800 + si * 240 + st * (si * 9 - 30)
  serie$man <- round(tot_bef * 0.51)
  serie$kvinnor <- tot_bef - serie$man
  serie$befolkning <- serie$man + serie$kvinnor
  serie$inflyttad <- 40 + si * 8 + st * 3
  serie$utflyttad <- 60 + si * 3 + st * 2
  serie <- serie[order(serie$ar, serie$omrade), ]
  rownames(serie) <- NULL

  # De största pendlingsriktningarna (kommunnamn i demot)
  riktning <- do.call(rbind, lapply(1:3, function(r) data.frame(
    ar = rutnat$ar, omrade = rutnat$omrade, rang = r,
    kommunnamn = c("Falun", "Borlänge", "Avesta")[(rutnat$i + r - 2) %% 3 + 1],
    antal = round((120 - r * 30) + rutnat$i * 4 + rutnat$t * 2), stringsAsFactors = FALSE)))
  riktning$kommunkod <- NA_character_
  riktning <- riktning[order(riktning$ar, riktning$omrade, riktning$rang),
                       c("ar", "omrade", "rang", "kommunkod", "kommunnamn", "antal")]
  rownames(riktning) <- NULL

  # Pendling: bred tabell per kön, som i databasen (Totalt är summan av Kvinnor och Män)
  pend_kon <- function(andel, kon) data.frame(
    ar = rutnat$ar, omrade = rutnat$omrade, kon = kon,
    borarbetar = round((400 + rutnat$i * 20 + rutnat$t * 4) * andel),
    utpendling = round((90 + rutnat$i * 5 + rutnat$t * 4) * andel),
    inpendling = round((60 + rutnat$i * 6 + rutnat$t * 4) * andel),
    stringsAsFactors = FALSE)
  pendling <- rbind(pend_kon(0.52, "Män"), pend_kon(0.48, "Kvinnor"))
  pendling$dagbef <- pendling$borarbetar + pendling$inpendling
  pendling$nattbef <- pendling$borarbetar + pendling$utpendling
  pendling$uppgift_arb_saknas <- round(pendling$nattbef * 0.1)
  tot <- aggregate(cbind(borarbetar, utpendling, inpendling, dagbef, nattbef, uppgift_arb_saknas) ~ ar + omrade,
                   data = pendling, FUN = sum)
  pendling <- rbind(pendling, cbind(tot[c("ar", "omrade")], kon = "Totalt",
                                    tot[setdiff(names(tot), c("ar", "omrade"))])[names(pendling)])
  pendling <- pendling[order(pendling$ar, pendling$omrade, match(pendling$kon, c("Totalt", "Män", "Kvinnor"))), ]
  rownames(pendling) <- NULL


  # Personbilar per drivmedel: elbilar och laddhybrider ökar över tiden
  bil_tot <- 500 + rutnat$i * 120 + rutnat$t * 10
  andelar <- cbind(bensin = 0.60 - 0.04 * rutnat$t, diesel = 0.30 - 0.035 * rutnat$t,
                   etanol = 0.005, gas = 0.003, elhybrid = 0.02 + 0.01 * rutnat$t,
                   laddhybrid = 0.015 + 0.012 * rutnat$t + 0.002 * rutnat$i,
                   el = 0.01 + 0.015 * rutnat$t + 0.003 * rutnat$i)
  antal_bil <- round(bil_tot * andelar)
  bilar_distrikt <- data.frame(ar = rutnat$ar, omrade = rutnat$omrade, antal_bil,
                               stringsAsFactors = FALSE)
  bilar_distrikt$ovriga <- pmax(bil_tot - rowSums(antal_bil), 0)
  names(bilar_distrikt)[3:10] <- paste0("personbilar_", c(colnames(andelar), "ovriga"))
  bilar_distrikt <- bilar_distrikt[order(bilar_distrikt$ar, bilar_distrikt$omrade), ]
  rownames(bilar_distrikt) <- NULL
  # Kommuner (två i demot) med län och riket som jämförelse
  bk <- bilar_distrikt
  bk$kommun <- kommun_for_distrikt(bk$omrade)
  kol_bil <- grep("^personbilar_", names(bk), value = TRUE)
  bilar_kommun <- aggregate(bk[kol_bil], by = list(ar = bk$ar, kommun = bk$kommun), FUN = sum)
  lan <- aggregate(bk[kol_bil], by = list(ar = bk$ar), FUN = sum)
  lan$kommun <- "Dalarnas län"
  riket <- lan
  riket$kommun <- "Riket"
  riket[kol_bil] <- round(riket[kol_bil] * 40)
  bilar_kommun <- rbind(bilar_kommun, lan[names(bilar_kommun)], riket[names(bilar_kommun)])
  bilar_kommun <- bilar_kommun[order(bilar_kommun$ar, bilar_kommun$kommun), ]
  rownames(bilar_kommun) <- NULL

  list(inkomst = inkomst, hushall_inkomst = hushall, ekonomisk_standard = ek,
       sysselsattning_alder = syss_alder, sysselsattning_kon = syss_kon, pendling = pendling,
       flytt_serie_ar = serie, riktning_storst_pendling = riktning,
       bilar_distrikt = bilar_distrikt, bilar_kommun = bilar_kommun,
       tabellfel = character())
}

APP_TITEL <- "Lokala ekonomier"
APP_BESKRIVNING <- "Statistik över Dalarnas distrikt: befolkning, inkomst, arbetsmarknad, pendling, näringsliv och hushållskostnader."

geodata_referens <- list(
  databas = "geodata", schema = "karta",
  distrikt = "distrikt", kommun = "kommun_scb"
)

skapa_exempeldata <- function() {
  omraden <- data.frame(
    omrade = sprintf("demo_%02d", 1:8),
    namn = paste("Exempeldistrikt", LETTERS[1:8])
  )
  omraden$kommunkod <- kommun_for_distrikt(omraden$omrade)
  flytt <- expand.grid(
    ar = 2020:2024, omrade = omraden$omrade,
    stringsAsFactors = FALSE
  )
  i <- match(flytt$omrade, omraden$omrade)
  t <- flytt$ar - 2020
  flytt$befolkning <- 800 + i * 240 + t * (i * 9 - 30)
  flytt$inflyttad <- 40 + i * 8 + t * 3
  flytt$utflyttad <- 60 + i * 3 + t * 2
  flytt$flyttnetto <- flytt$inflyttad - flytt$utflyttad

  utbildning <- expand.grid(
    ar = 2020:2024, omrade = omraden$omrade,
    kon = c("Kvinnor", "Män", "Totalt"), stringsAsFactors = FALSE
  )
  i <- match(utbildning$omrade, omraden$omrade)
  t <- utbildning$ar - 2020
  multiplikator <- ifelse(utbildning$kon == "Totalt", 2, 1)
  utbildning$antal_forgymnasial <- (40 + i * 3 - t) * multiplikator
  utbildning$antal_gymnasial <- (130 + i * 9 + t) * multiplikator
  utbildning$antal_eftergymnasial <- (70 + i * 12 + t * 4) * multiplikator
  utbildning$antal_okand <- (5 + i) * multiplikator
  utbildning$totalt <- rowSums(utbildning[c(
    "antal_forgymnasial", "antal_gymnasial",
    "antal_eftergymnasial", "antal_okand"
  )])
  c(
    list(
      omraden = omraden, flytt_summering = flytt, utbildning = utbildning,
      distrikt = NULL, kommun = NULL, kommun_lm = NULL, exempeldata = TRUE,
      kalla = "Syntetiska exempeldata – inte statistik om Dalarna"
    ),
    skapa_exempeltabeller(omraden)
  )
}

validera_appdata <- function(data) {
  kontrakt <- list(
    omraden = c("omrade", "namn"),
    flytt_summering = c(
      "ar", "omrade", "befolkning", "inflyttad", "utflyttad", "flyttnetto"
    ),
    utbildning = c(
      "ar", "omrade", "kon", "totalt", "antal_forgymnasial",
      "antal_gymnasial", "antal_eftergymnasial", "antal_okand"
    )
  )
  nycklar <- list(
    omraden = "omrade", flytt_summering = c("ar", "omrade"),
    utbildning = c("ar", "omrade", "kon")
  )
  for (tabell in names(kontrakt)) {
    df <- data[[tabell]]
    if (!is.data.frame(df) || !all(kontrakt[[tabell]] %in% names(df))) {
      stop(paste("Saknade tabeller eller kolumner:", tabell), call. = FALSE)
    }
    if (!is.character(df$omrade) || anyNA(df[nycklar[[tabell]]]) ||
        any(!nzchar(df$omrade)) || anyDuplicated(df[nycklar[[tabell]]])) {
      stop(paste("Ogiltiga eller dubbla nycklar:", tabell), call. = FALSE)
    }
    if (tabell != "omraden") {
      matt <- setdiff(kontrakt[[tabell]], c("omrade", "kon"))
      if (!all(vapply(df[matt], is.numeric, logical(1))) ||
          any(!is.finite(df$ar)) || any(df$ar != trunc(df$ar)) ||
          any(!df$omrade %in% data$omraden$omrade)) {
        stop(paste("Ogiltiga år, mått eller områdesnycklar:", tabell), call. = FALSE)
      }
      varden <- unlist(df[setdiff(matt, "ar")], use.names = FALSE)
      if (any(!is.finite(varden) & !is.na(varden))) {
        stop(paste("Oändliga mått:", tabell), call. = FALSE)
      }
      antal <- unlist(df[setdiff(matt, c("ar", "flyttnetto"))], use.names = FALSE)
      if (any(antal < 0, na.rm = TRUE)) {
        stop(paste("Negativa antal:", tabell), call. = FALSE)
      }
    }
  }
  if (!is.character(data$omraden$namn) || anyNA(data$omraden$namn) ||
      any(!nzchar(data$omraden$namn)) ||
      !all(data$utbildning$kon %in% c("Kvinnor", "Män", "Totalt")) ||
      !is.logical(data$exempeldata) || length(data$exempeldata) != 1 ||
      is.na(data$exempeldata) ||
      !is.character(data$kalla) || length(data$kalla) != 1 ||
      is.na(data$kalla) || !nzchar(data$kalla)) {
    stop("Ogiltiga namn, könsvärden eller källmetadata.", call. = FALSE)
  }
  for (lager in c("distrikt", "kommun")) {
    geo <- data[[lager]]
    if (is.null(geo)) next
    if (!requireNamespace("sf", quietly = TRUE) || !inherits(geo, "sf") ||
        is.na(sf::st_crs(geo)) ||
        any(!as.character(sf::st_geometry_type(geo)) %in% c("POLYGON", "MULTIPOLYGON")) ||
        any(sf::st_is_empty(geo)) || !all(sf::st_is_valid(geo))) {
      stop(paste("Ogiltig polygongeometri eller saknat CRS:", lager), call. = FALSE)
    }
    if (lager == "distrikt" &&
        (!is.character(geo$omrade) || anyNA(geo$omrade) ||
         anyDuplicated(geo$omrade) ||
         !setequal(geo$omrade, data$omraden$omrade))) {
      stop("Distriktskartan måste ha en unik omrade-nyckel per område.", call. = FALSE)
    }
  }
  # Inkomst, hushållsinkomst, ekonomisk standard och sysselsättning (valfria tabeller)
  validera_tabeller(data)
  data
}

# Datakälla i prioritetsordning:
#  1. options(lokala_ekonomier.data = <lista>) – färdigt objekt (t.ex. vid test)
#  2. Databasen, om options(lokala_ekonomier.databas = TRUE)
#  3. Syntetiska exempeldata (fallback, även om databashämtningen misslyckas)
# Tabellerna i databasen ska redan vara röjandegranskade.

#============================================================================
# DEL 2: Hämtning ur databasen
#============================================================================
## Hämtar färdiga, röjandegranskade tabeller ur databasen och mappar dem till appens datakontrakt.
## Läser endast; skriver aldrig. Anslutningsuppgifterna anges i ale_inst nedan.

ale_inst <- list(
  db_name_sek = "sekretess",                      # databas för tabellerna
  db_user_sek = "shiny_las_sekretess",            # användare med enbart läsrättighet
  db_name_geo = "geodata",                        # databas för kartor
  schema = "ale",
  tabell_flytt = "flytt_sum",
  tabell_utbildning = "utbildning",
  tabeller = list(                      # tabellnamn
    inkomst = "inkomst", hushall_inkomst = "hushall_inkomst",
    ekonomisk_standard = "ekonomisk_standard",
    sysselsattning_alder = "sysselsattning_alder",
    sysselsattning_kon = "sysselsattning_kon",
    pendling = "pendling",
    riktning_storst_pendling = "riktning_storst_pendling",
    flytt_serie_ar = "flytt_serie_ar",
    bilar_distrikt = "bilar_distrikt",
    bilar_kommun = "bilar_kommun",
    flytt_civilstand = "flytt_civilstand",
    sammanraknad_forv_inkomst = "sammanraknad_forv_inkomst",
    storlek_hushall = "storlek_hushall",
    antal_anstallda = "antal_anstallda",
    foretag_bransch = "foretag_bransch",
    handel = "handel",
    konsumtion_ind = "konsumtion_ind",
    konsumtion_hus = "konsumtion_hus"
  ),
  lanskod = "20"
)

intern_kol <- function(df, monster, tabell) {
  traff <- grep(monster, names(df), value = TRUE)
  traff <- traff[!flaggkolumn(traff)]
  if (length(traff) < 1) {
    stop(sprintf("Hittar ingen kolumn som matchar '%s' i %s. Kolumner: %s",
                 monster, tabell, paste(names(df), collapse = ", ")), call. = FALSE)
  }
  traff[1]
}

# Kommungeometrin behåller kommunkod (fyra siffror) och kommunnamn när kolumnerna kan identifieras,
# så att pendlingsriktningar kan kopplas till kommuner på kartan.
forbered_kommungeometri <- function(geo) {
  nm <- names(geo)
  kod_kol <- grep("^(kommunkod|kommun_kod|kommunkod_tx|knkod|kn_kod|kommunid|kommun_id|kod)$", nm,
                  ignore.case = TRUE, value = TRUE)[1]
  if (is.na(kod_kol)) {
    # Annars: första textkolumn där alla värden är fyra siffror som börjar på länskoden
    for (k in setdiff(nm, attr(geo, "sf_column"))) {
      v <- as.character(geo[[k]])
      if (all(grepl("^20\\d{2}$", v[!is.na(v)])) && any(!is.na(v))) { kod_kol <- k; break }
    }
  }
  namn_kol <- grep("^(kommunnamn|kommun_namn|knnamn|namn|name|kommun)$", setdiff(nm, kod_kol),
                   ignore.case = TRUE, value = TRUE)[1]
  message("Kommungeometri: kod = ", if (is.na(kod_kol)) "saknas" else kod_kol,
          ", namn = ", if (is.na(namn_kol)) "saknas" else namn_kol)
  ut <- sf::st_sf(
    kommunkod = if (is.na(kod_kol)) NA_character_ else sprintf("%04d", suppressWarnings(as.integer(as.character(geo[[kod_kol]])))),
    kommunnamn = if (is.na(namn_kol)) NA_character_ else as.character(geo[[namn_kol]]),
    geometry = sf::st_geometry(geo))
  sf::st_make_valid(ut)
}

# Lantmäteriets kommungränser (tabellen lan_lm i geodatabasen) för kartan under Skapa område.
# Schema och kolumnnamn slås upp i databasen (information_schema) i stället för att antas, och länet
# filtreras på kommunkod som börjar med länskoden. Går något fel returneras NULL och Skapa område
# använder SCB:s kommungeometri (appdata$kommun) i stället.
hamta_kommun_lm <- function(con_geo, lanskod, tabell = "lan_lm") {
  if (is.null(con_geo)) return(NULL)
  tryCatch({
    t <- DBI::dbGetQuery(con_geo, paste0(
      "SELECT table_schema, table_name FROM information_schema.tables WHERE table_name ILIKE '", tabell, "'"))
    if (!nrow(t)) { message("lan_lm: tabellen hittades inte i geodatabasen."); return(NULL) }
    schema <- if ("karta" %in% t$table_schema) "karta" else t$table_schema[1]
    namn <- t$table_name[t$table_schema == schema][1]
    kol <- DBI::dbGetQuery(con_geo, paste0(
      "SELECT column_name FROM information_schema.columns WHERE table_schema = '", schema,
      "' AND table_name = '", namn, "'"))$column_name
    message("lan_lm: ", schema, ".", namn, " med kolumnerna ", paste(kol, collapse = ", "))
    kodkol <- grep("^(kommunkod|kommun_kod|kommunkod_tx|knkod|kn_kod|kommunid|kommun_id|kommunkod_t?x?)$", kol,
                   ignore.case = TRUE, value = TRUE)[1]
    lankol <- grep("^(lanskod_tx|lanskod|lankod|lan_kod|lanskod_t?x?)$", kol, ignore.case = TRUE, value = TRUE)[1]
    where <- if (!is.na(lankol)) paste0("WHERE ", lankol, "::text = '", lanskod, "'")
    else if (!is.na(kodkol)) paste0("WHERE ", kodkol, "::text LIKE '", lanskod, "%'")
    else NULL
    geo <- if (is.null(where)) rdgis::postgis_postgistabell_till_sf(con_geo, schema, namn)
    else rdgis::postgis_postgistabell_till_sf(con_geo, schema, namn, query = where)
    if (is.null(geo) || !nrow(geo)) { message("lan_lm: inga rader för länet."); return(NULL) }
    ut <- forbered_kommungeometri(geo)
    # Kommunkoden kan sakna kolumn (kommunkod = NA); då filtreras inget mer och namnet får räcka.
    if (!all(is.na(ut$kommunkod))) ut <- ut[!is.na(ut$kommunkod) & startsWith(ut$kommunkod, lanskod), ]
    if (!nrow(ut)) NULL else ut
  }, error = function(e) { message("lan_lm: ", conditionMessage(e)); NULL })
}

hamta_appdata_db <- function(inst = ale_inst) {
  # Två uppkopplingar: en för tabellerna och en för kartor.
  con_sek <- rdshinyappar::shiny_uppkoppling_las(db_name = inst$db_name_sek,
                                                 db_user = inst$db_user_sek)
  if (is.null(con_sek)) stop("Kunde inte ansluta till databasen.", call. = FALSE)
  on.exit(DBI::dbDisconnect(con_sek), add = TRUE)
  # Kartuppkopplingen öppnas först när tabellerna är lästa; misslyckas den visas appen utan karta.
  con_geo <- NULL
  on.exit(if (!is.null(con_geo)) DBI::dbDisconnect(con_geo), add = TRUE)

  las <- function(tabell) {
    df <- rdpostgres::postgres_tabell_till_df(con_sek, inst$schema, tabell)
    if (is.null(df)) stop(paste("Kunde inte läsa", tabell), call. = FALSE)
    names(df) <- tolower(names(df))
    df
  }

  # --- Flytt och befolkning --------------------------------------------------
  f <- las(inst$tabell_flytt)
  flytt <- data.frame(
    ar = as.integer(f[[intern_kol(f, "^ar$", inst$tabell_flytt)]]),
    omrade = as.character(f[[intern_kol(f, "^omrade$", inst$tabell_flytt)]]),
    befolkning = as.numeric(f[[intern_kol(f, "^befolkning$", inst$tabell_flytt)]]),
    inflyttad = as.numeric(f[[intern_kol(f, "^inflyttad$", inst$tabell_flytt)]]),
    utflyttad = as.numeric(f[[intern_kol(f, "^utflyttad$", inst$tabell_flytt)]])
  )
  flytt$flyttnetto <- if ("flyttnetto" %in% names(f)) as.numeric(f$flyttnetto) else
    flytt$inflyttad - flytt$utflyttad
  # Ev. könsuppdelade rader ska inte dubblera nyckeln: behåll totalrad.
  if ("kon" %in% names(f)) flytt <- flytt[is.na(f$kon) | normalisera_kon(f$kon) %in% "Totalt", ]
  flaggor_flytt <- {
    rad <- if ("kon" %in% names(f)) is.na(f$kon) | normalisera_kon(f$kon) %in% "Totalt" else rep(TRUE, nrow(f))
    fk <- names(f)[flaggkolumn(names(f))]
    if (length(fk)) cbind(flytt[c("ar", "omrade")], f[rad, fk, drop = FALSE]) else NULL
  }

  # --- Utbildning (bred tabell: antal_<nivå> per kön) -------------------------
  u <- las(inst$tabell_utbildning)
  # Könsvärdena i databasen är gemener (man, kvinnor, totalt)
  kon <- normalisera_kon(u[[intern_kol(u, "^kon$", inst$tabell_utbildning)]])
  nivakol <- function(m) intern_kol(u, paste0("^antal_(.*_)?(", m, ")"), inst$tabell_utbildning)
  utb <- data.frame(
    ar = as.integer(u[[intern_kol(u, "^ar$", inst$tabell_utbildning)]]),
    omrade = as.character(u[[intern_kol(u, "^omrade$", inst$tabell_utbildning)]]),
    kon = kon,
    antal_forgymnasial = as.numeric(u[[nivakol("forgymn")]]),
    antal_gymnasial = as.numeric(u[[nivakol("gymn")]]),
    antal_eftergymnasial = as.numeric(u[[nivakol("efter")]]),
    antal_okand = as.numeric(u[[nivakol("okand|saknas|uppgift")]])
  )
  # Andelar (0–1) som är färdigräknade och röjandegranskade (andel_forgymnasial m.fl.).
  # Appen räknar inga andelar själv; saknas kolumnerna visas bara antal.
  andelkol <- names(u)[grepl("^andel_", names(u)) & !flaggkolumn(names(u))]
  for (k in andelkol) utb[[k]] <- as.numeric(u[[k]])
  # Totalt: saknas kolumnen räknas den ut, men ett dolt nivåvärde ger dolt totalt (NA), inte en för låg summa
  utb$totalt <- if ("totalt" %in% names(u)) as.numeric(u$totalt) else
    ifelse(rowSums(is.na(utb[c("antal_forgymnasial", "antal_gymnasial", "antal_eftergymnasial", "antal_okand")])) > 0,
           NA_real_,
           rowSums(utb[c("antal_forgymnasial", "antal_gymnasial", "antal_eftergymnasial", "antal_okand")]))
  flaggor_utb <- {
    fk <- names(u)[flaggkolumn(names(u))]
    if (length(fk)) cbind(utb[c("ar", "omrade", "kon")], u[fk]) else NULL
  }
  if (!is.null(flaggor_utb)) flaggor_utb <- flaggor_utb[!is.na(utb$kon), , drop = FALSE]
  utb <- utb[!is.na(utb$kon), ]    # rader med okänt kön ingår inte

  # --- Inkomst, hushållsinkomst, ekonomisk standard och sysselsättning --------
  tab <- hamta_fem_tabeller(las, inst)

  # --- Geometri (geodata-databasen) --------------------------------------------
  con_geo <- rdshinyappar::shiny_uppkoppling_las(db_name = inst$db_name_geo)
  if (is.null(con_geo)) message("Kunde inte ansluta till geodata – kartan visas inte.")
  geo_distrikt <- if (is.null(con_geo)) NULL else tryCatch(
    rdgis::postgis_postgistabell_till_sf(con_geo, "karta", "distrikt",
                                         query = paste0("WHERE lankod = '", inst$lanskod, "'")),
    error = function(e) { message("Distriktsgeometri: ", conditionMessage(e)); NULL })
  geo_kommun <- if (is.null(con_geo)) NULL else tryCatch(
    rdgis::postgis_postgistabell_till_sf(con_geo, "karta", "kommun_scb",
                                         query = paste0("WHERE lanskod_tx = '", inst$lanskod, "'")),
    error = function(e) { message("Kommungeometri: ", conditionMessage(e)); NULL })

  kommun_lm <- hamta_kommun_lm(con_geo, inst$lanskod)

  # Distriktslistan byggs av de tabeller som definierar distrikten. bilar_distrikt ingår inte:
  # den kan innehålla koder utanför Dalarna (exklaver som ligger under en annan kommun), och
  # sådana rader ignoreras nedan i stället för att ge distrikt utan geometri.
  koder <- sort(unique(c(flytt$omrade, utb$omrade,
                         unlist(lapply(tab$tabeller[setdiff(names(tab$tabeller), c("bilar_distrikt", names(tabellkontrakt_ny)))],
                                       function(d) d$omrade), use.names = FALSE))))
  if (!is.null(tab$tabeller$bilar_distrikt)) {
    bd <- tab$tabeller$bilar_distrikt
    # Ett distrikt som finns i länets geometri men saknas i de andra tabellerna (t.ex. för att det
    # saknar rader där) ska ändå få behålla sina bilrader. Bara koder som varken finns bland
    # distrikten eller i länets geometri räknas som "utanför".
    geo_koder <- if (is.null(geo_distrikt)) character(0) else as.character(geo_distrikt$distriktskod)
    nya <- setdiff(intersect(unique(bd$omrade), geo_koder), c(koder, "(alla)"))
    if (length(nya)) {
      message("bilar_distrikt: ", length(nya), " distrikt finns i geometrin men saknas i övriga tabeller ",
              "och läggs till (t.ex. ", paste(head(nya, 3), collapse = ", "), ").")
      koder <- sort(c(koder, nya))
    }
    utanfor <- !bd$omrade %in% koder
    if (any(utanfor) && !is.null(con_geo)) {
      # Felsökning: finns de utelämnade koderna alls i distriktstabellen, och vilket län har de då?
      sok <- unique(as.character(bd$omrade[utanfor]))
      fyll <- tryCatch(
        rdgis::postgis_postgistabell_till_sf(con_geo, "karta", "distrikt",
                                             query = paste0("WHERE distriktskod IN ('", paste(sok, collapse = "','"), "')")),
        error = function(e) NULL)
      if (is.null(fyll) || nrow(fyll) == 0) {
        message("Felsökning: ingen av koderna ", paste(head(sok, 5), collapse = ", "),
                " finns i karta.distrikt (kolumnen distriktskod).")
      } else {
        lk <- intersect(c("lankod", "lankod_tx", "lan_kod"), names(fyll))
        message("Felsökning: ", nrow(fyll), " av koderna finns i karta.distrikt med ",
                if (length(lk)) paste0(lk[1], " = ", paste(unique(fyll[[lk[1]]]), collapse = "/"), " (appen filtrerar på ", inst$lanskod, ")")
                else "okänd länskolumn", ".")
      }
    }
    if (any(utanfor)) {
      message("bilar_distrikt: ", sum(utanfor), " rader med ", length(unique(bd$omrade[utanfor])),
              " distriktskoder som saknas bland distrikten utelämnas (t.ex. ",
              paste(head(unique(bd$omrade[utanfor]), 3), collapse = ", "), ").")
      tab$tabeller$bilar_distrikt <- bd[!utanfor, , drop = FALSE]
    }
  }
  # "(alla)" är en markör för tabeller utan distriktskolumn (riktning_storst_pendling), inget distrikt
  koder <- setdiff(koder, "(alla)")
  namn <- koder
  kommunkod <- rep(NA_character_, length(koder))
  if (!is.null(geo_distrikt)) {
    geo_distrikt$omrade <- as.character(geo_distrikt$distriktskod)
    # Kommunkod per distrikt: ur en kolumn i distriktsgeometrin om det finns en (före beskärningen nedan)
    kk <- grep("^(kommunkod|kommun_kod|kommunkod_tx|knkod|kn_kod|kommunid|kommun_id)$", names(geo_distrikt),
               ignore.case = TRUE, value = TRUE)[1]
    if (!is.na(kk)) {
      kv <- sprintf("%04d", suppressWarnings(as.integer(as.character(geo_distrikt[[kk]]))))
      kommunkod <- kv[match(koder, geo_distrikt$omrade)]
    }
    nk <- grep("^(distriktsnamn|distrikt_namn|namn|name)$", names(geo_distrikt),
               ignore.case = TRUE, value = TRUE)
    if (length(nk)) namn <- geo_distrikt[[nk[1]]][match(koder, geo_distrikt$omrade)]
    namn <- ifelse(is.na(namn), paste("Distrikt", koder), as.character(namn))
    geo_distrikt <- sf::st_make_valid(geo_distrikt[geo_distrikt$omrade %in% koder, "omrade"])
    if (!setequal(geo_distrikt$omrade, koder)) {
      warning("Geometri saknas för vissa distriktskoder – kartan visas inte.")
      geo_distrikt <- NULL
    }
  } else namn <- paste("Distrikt", koder)
  if (!is.null(geo_kommun)) geo_kommun <- forbered_kommungeometri(geo_kommun)
  # Pendlingsmål utanför Dalarna: namn och geometri hämtas för de kommuner som förekommer i
  # riktning_storst_pendling men inte ingår i länets kommungeometri. Går det inte visas koden eller namnet
  # utan karta, med tillägget (utanför Dalarna).
  kommun_utanfor <- NULL
  rk <- tab$tabeller$riktning_storst_pendling
  if (!is.null(con_geo) && !is.null(rk) && !is.null(geo_kommun) && "kommunkod" %in% names(rk)) {
    behov <- setdiff(unique(stats::na.omit(as.character(rk$kommunkod))), geo_kommun$kommunkod)
    if (length(behov)) kommun_utanfor <- tryCatch({
      lan <- sort(unique(substr(behov, 1, 2)))
      gu <- rdgis::postgis_postgistabell_till_sf(con_geo, "karta", "kommun_scb",
                                                 query = paste0("WHERE lanskod_tx IN ('", paste(lan, collapse = "','"), "')"))
      gu <- forbered_kommungeometri(gu)
      gu <- gu[gu$kommunkod %in% behov, ]
      message("Kommuner utanför Dalarna (pendlingsmål): geometri för ", nrow(gu), " av ", length(behov), ".")
      if (nrow(gu)) gu else NULL
    }, error = function(e) { message("Kommuner utanför Dalarna: ", conditionMessage(e)); NULL })
  }
  # Saknas kommunkod i distriktsgeometrin: placera en punkt i varje distrikt och se vilken kommun den ligger i
  if (!is.null(geo_distrikt) && !is.null(geo_kommun) && anyNA(kommunkod) && !all(is.na(geo_kommun$kommunkod))) {
    kommunkod_geo <- tryCatch({
      pkt <- suppressWarnings(sf::st_point_on_surface(sf::st_transform(geo_distrikt, sf::st_crs(geo_kommun))))
      j <- sf::st_join(pkt, geo_kommun["kommunkod"], join = sf::st_within)
      j <- j[!duplicated(j$omrade), ]
      j$kommunkod[match(koder, j$omrade)]
    }, error = function(e) { message("Kommunkoppling för distrikt: ", conditionMessage(e)); rep(NA_character_, length(koder)) })
    kommunkod[is.na(kommunkod)] <- kommunkod_geo[is.na(kommunkod)]
  }
  message("Kommunkod hittades för ", sum(!is.na(kommunkod)), " av ", length(koder), " distrikt.")

  c(
    list(
      omraden = data.frame(omrade = koder, namn = namn, kommunkod = kommunkod, stringsAsFactors = FALSE),
      flytt_summering = flytt, utbildning = utb,
      distrikt = geo_distrikt, kommun = geo_kommun, kommun_lm = kommun_lm, kommun_utanfor = kommun_utanfor, exempeldata = FALSE,
      kalla = "Källa: Dalarnas mikrodatabas (SCB), bearbetning av Samhällsanalys, Region Dalarna",
      tabellfel = tab$fel,
      flaggor = c(tab$flaggor,
                  Filter(Negate(is.null), list(flytt_summering = flaggor_flytt, utbildning = flaggor_utb)))
    ),
    tab$tabeller
  )
}

#============================================================================
# DEL 3: Val av datakälla och globala objekt
#============================================================================
appdata_kalla <- getOption("lokala_ekonomier.data", default = NULL)
if (is.null(appdata_kalla) && isTRUE(getOption("lokala_ekonomier.databas", TRUE))) {
  appdata_kalla <- tryCatch(
    validera_appdata(hamta_appdata_db()),
    error = function(e) {
      message("Databashämtning misslyckades, använder exempeldata: ", conditionMessage(e))
      NULL
    }
  )
}
if (is.null(appdata_kalla)) appdata_kalla <- skapa_exempeldata()
appdata <- validera_appdata(appdata_kalla)
# Källtext med röjandeflagga, för diagram över röjandegranskade uppgifter (bilar använder appdata$kalla utan flagga)
kalla_rojd_bas <- paste0(appdata$kalla, "\n", rojd_bildtext)
# Jämförelsemått mellan distrikt. Tabellen anger varifrån måttet hämtas.
indikatorer <- list(
  "Flytt och befolkning" = c("Befolkning" = "befolkning", "Inflyttade" = "inflyttad",
                             "Utflyttade" = "utflyttad", "Flyttnetto" = "flyttnetto"),
  "Hushållens inkomst" = c("Antal hushåll" = "antal_hus", "Medelinkomst, hushåll" = "medel_ink",
                           "Medianinkomst, hushåll" = "median_ink")
)
indikatorkalla <- c(befolkning = "flytt_summering", inflyttad = "flytt_summering",
                    utflyttad = "flytt_summering", flyttnetto = "flytt_summering",
                    antal_hus = "hushall_inkomst", medel_ink = "hushall_inkomst",
                    median_ink = "hushall_inkomst")
indikatornamn <- unlist(indikatorer, use.names = TRUE)
names(indikatornamn) <- sub("^[^.]*\\.", "", names(indikatornamn))
# Mått för "Jämför på karta". Bara mått som går att jämföra mellan distrikt av olika storlek:
# medelvärden, medianer och andelar eller kvoter. Rena antal ingår inte, eftersom de mest speglar
# hur stort distriktet är. Varje mått räknas ur publicerade värden; om någon del är dolt (NA)
# blir distriktet grått. Inget summeras över dolda celler.
# enhet = text i teckenförklaring och tabell, dec = antal decimaler.
kartindikatorer <- list(
  "Inkomst" = c("Medelinkomst, hushåll" = "k_medel_ink", "Medianinkomst, hushåll" = "k_median_ink"),
  "Befolkning och flytt" = c("Flyttnetto per 1 000 invånare" = "k_flyttnetto_per",
                             "Befolkningsförändring från föregående år" = "k_bef_forandring",
                             "Dagbefolkning i procent av nattbefolkning" = "k_dag_natt"),
  "Utbildning" = c("Andel med eftergymnasial utbildning (25–65 år)" = "k_eftergym"),
  "Bilinnehav" = c("Andel elektrifierade personbilar" = "k_bil_elektrifierade",
                   "Andel laddbara personbilar" = "k_bil_laddbara",
                   "Andel eldrivna personbilar" = "k_bil_el")
)
kartindikator_info <- list(
  k_medel_ink = list(enhet = "kr", dec = 0), k_median_ink = list(enhet = "kr", dec = 0),
  k_flyttnetto_per = list(enhet = "per 1 000", dec = 1), k_bef_forandring = list(enhet = "%", dec = 1),
  k_dag_natt = list(enhet = "%", dec = 1), k_eftergym = list(enhet = "%", dec = 1),
  k_bil_elektrifierade = list(enhet = "%", dec = 1), k_bil_laddbara = list(enhet = "%", dec = 1),
  k_bil_el = list(enhet = "%", dec = 2)
)
omradesval <- setNames(
  appdata$omraden$omrade,
  paste0(appdata$omraden$namn, " (", appdata$omraden$omrade, ")")
)
arval <- sort(unique(c(
  appdata$flytt_summering$ar, appdata$utbildning$ar,
  # bilar_distrikt styr inte årsvalet: ett senare bilår ska inte bli förvalt år för övriga flikar
  unlist(lapply(setdiff(names(tabellkontrakt), c("flytt_serie_ar", "bilar_distrikt")),
                function(n) appdata[[n]]$ar), use.names = FALSE)
)))

# Val och ordning för de nya tabellerna
inkomstmatt <- c("Medelinkomst" = "medel_ink", "Medianinkomst" = "median_ink")
blockval <- c("Näringsgren" = "naringsgren", "Sektor" = "sektor", "Totalt" = "totalt")
# Näringsliv visar bara näringsgren och sektor; totalen hör till Arbetsmarknad
blockval_syss <- c("Näringsgren" = "naringsgren", "Sektor" = "sektor")
# Val av totalt eller uppdelat på kön
visaval <- c("Totalt", "Uppdelat på kön")
aldersgruppsordning <- if (is.null(appdata$inkomst)) character() else
  sortera_naturligt(appdata$inkomst$aldersgrupp)
# Åldersgrupperna i sysselsattning_alder är kolumner. Kolumnen totalt (om den finns)
# summeras inte med åldersgrupperna.
alderskolumner <- if (is.null(appdata$sysselsattning_alder)) character() else
  sortera_naturligt(setdiff(names(appdata$sysselsattning_alder),
                            tabellkontrakt$sysselsattning_alder$nyckel))
summakolumner <- setdiff(alderskolumner, "totalt")
utbildningsnivaer <- c(
  antal_forgymnasial = "Förgymnasial", antal_gymnasial = "Gymnasial",
  antal_eftergymnasial = "Eftergymnasial", antal_okand = "Uppgift saknas"
)

skapa_diagram <- function(data, x, y, titel, linje = FALSE) {
  # Paketets summering får inte omvandla saknade observationer till noll.
  if (requireNamespace("rddiagram", quietly = TRUE) &&
      all(is.finite(data[[y]]))) {
    funktion <- if (linje) rddiagram::SkapaLinjeDiagram else rddiagram::SkapaStapelDiagram
    return(funktion(
      skickad_df = data, skickad_x_var = x, skickad_y_var = y,
      output_mapp = tempdir(), filnamn_diagram = "lokala_ekonomier",
      diagram_titel = titel, diagram_capt = appdata$kalla,
      manual_x_axis_title = NULL, manual_y_axis_title = "Antal",
      manual_color = rd_farg$primar, lagg_pa_logga = FALSE,
      skriv_till_diagramfil = FALSE
    ))
  }
  p <- ggplot(data, aes(x = .data[[x]], y = .data[[y]]))
  p <- if (linje) p + geom_line(aes(group = 1), colour = rd_farg$primar) +
    geom_point(colour = rd_farg$primar) else p + geom_col(fill = rd_farg$primar)
  p + theme_minimal(base_size = 12) +
    labs(title = titel, x = NULL, y = "Antal", caption = appdata$kalla)
}
