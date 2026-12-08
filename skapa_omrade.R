# =============================================================================
# SKAPA OMRÅDE: användaren ritar ett eget område på en karta och hämtar det som GeoPackage.
#
# Användning (se även ändringarna i global.R, ui.R och server.R):
#   global.R:  source("skapa_omrade.R", encoding = "UTF-8")
#   ui.R:      skapa_omrade_ui()                 # som en flik i tabsetPanel(id = "flikval", ...)
#   server.R:  skapa_omrade_server(input, output, session)
#
# Kräver paketen leaflet och leaflet.extras (ritverktygen) samt sf. leaflet.extras måste finnas på servern där
# appen publiceras. Bakgrundskartan är OpenStreetMap. Kommungränserna kommer från Lantmäteriet (appdata$kommun_lm, tabellen lan_lm), annars från appdata$kommun.
#
# Filen som hämtas har en rad per område med kolumnerna
#   omrade   unik kod (text, utan å/ä/ö och mellanslag), samma form som i flytt_egna_omraden.R
#   namn     områdets namn, som användaren skrev det
#   yta_km2  yta i kvadratkilometer
# och ligger som standard i SWEREF 99 TM (EPSG:3006), som övrigt geodata hos Samhällsanalys.
# =============================================================================

# Ytor under detta (km2) får en extra varning. Det är bara en grov flagga: hur många invånare en yta
# rymmer beror på var den ligger. Sätt till 0 för att stänga av den extra varningen.
SKAPA_VARNA_UNDER_KM2 <- 0.5

# Export av egna områden. FALSE = funktionen är avstängd i nuläget: kartan och ritverktygen finns kvar,
# men knappen för att hämta filen är inaktiv (och själva nedladdningen stoppas även om någon anropar den direkt).
# Sätt till TRUE när det går att göra om egna områden till tabeller med röjandegranskning.
SKAPA_EXPORT_AKTIV <- FALSE

`%||%` <- function(a, b) if (is.null(a)) b else a

# Frihandsritning: en knapp "Frihand" i kartan. Med den aktiv håller man ned musknappen (eller fingret) och drar
# runt området; linjen förenklas och blir en yta i samma lager som de andra ritade ytorna, så att de går att
# redigera och ta bort med ritverktygen. Ytan skickas till Shiny som en vanlig ritad yta (samma händelse som
# polygonverktyget), så resten av koden behöver inte veta hur den ritades.
SKAPA_FRIHAND_JS <- r"-----(
function(el, x) {
  var map = this;
  if (map._rdFrihand) return;            // bara en gång per karta
  map._rdFrihand = true;
  var kontainer = map.getContainer();
  var grupp = null;
  try { grupp = map.layerManager.getLayerGroup('skapade', true); } catch (e) {}
  if (!grupp) { grupp = L.featureGroup().addTo(map); }

  // Utseende för knappen
  var st = document.createElement('style');
  st.textContent = '.rd-frihand a { width: auto !important; padding: 0 9px; font-size: 12px; font-weight: 600; ' +
    'line-height: 30px; color: #424242; } .rd-frihand a.rd-aktiv { background: #158daf; color: #fff; }';
  document.head.appendChild(st);

  // Register över alla ritade ytor (verktygets och frihandens). Servern får hela listan som en ögonblicksbild
  // (input <karta>_ytor) varje gång något ändras, så att den inte beror på i vilken ordning man ritar,
  // redigerar, tar bort eller skriver namn. Rensa tar bort ytorna ur kartan härifrån.
  var reg = [];
  var snapTimer = null;
  function skickaYtor() {
    clearTimeout(snapTimer);
    snapTimer = setTimeout(function () {
      var feats = [];
      reg.forEach(function (l) {
        try { var f = l.toGeoJSON(); f.properties = { _leaflet_id: L.stamp(l) }; feats.push(f); } catch (e) {}
      });
      if (window.Shiny && Shiny.setInputValue)
        Shiny.setInputValue(el.id + '_ytor', { features: feats, n: feats.length, t: Date.now() }, { priority: 'event' });
    }, 0);
  }
  function laggTill(l) { if (reg.indexOf(l) < 0) reg.push(l); skickaYtor(); }
  function tagBort(l) { var i = reg.indexOf(l); if (i >= 0) reg.splice(i, 1); skickaYtor(); }
  map.on('draw:created', function (e) { if (e.layer) laggTill(e.layer); });
  map.on('draw:edited', function () { skickaYtor(); });
  map.on('draw:deleted', function (e) {
    if (e.layers) e.layers.eachLayer(function (l) { var i = reg.indexOf(l); if (i >= 0) reg.splice(i, 1); });
    skickaYtor();
  });
  function rensaAlla() {
    reg.slice().forEach(function (l) {
      try { if (grupp.hasLayer(l)) grupp.removeLayer(l); } catch (e) {}
      try { map.removeLayer(l); } catch (e) {}
    });
    try { grupp.clearLayers(); } catch (e) {}   // även ytor som verktyget lagt i gruppen utan att vi känner till dem
    reg = [];
    skickaYtor();
  }
  window.__rdSkapa = window.__rdSkapa || {};
  window.__rdSkapa[el.id] = { rensa: rensaAlla };
  if (!window.__rdSkapaHandler && window.Shiny && Shiny.addCustomMessageHandler) {
    window.__rdSkapaHandler = true;
    Shiny.addCustomMessageHandler('skapa_rensa', function (m) {
      var h = window.__rdSkapa && window.__rdSkapa[m.id];
      if (h) h.rensa();
    });
  }

  var aktiv = false, ritar = false, punkter = [], linje = null, knapp = null;
  var ytstil = { color: '#e2a855', fillColor: '#ffd378', fillOpacity: 0.4, weight: 2 };

  function vaxla(pa) {
    aktiv = pa; ritar = false;
    if (pa) { map.dragging.disable(); map.doubleClickZoom.disable(); kontainer.style.cursor = 'crosshair'; kontainer.style.touchAction = 'none'; }
    else    { map.dragging.enable();  map.doubleClickZoom.enable();  kontainer.style.cursor = '';          kontainer.style.touchAction = ''; }
    if (knapp) knapp.classList.toggle('rd-aktiv', pa);
    if (linje) { map.removeLayer(linje); linje = null; }
  }

  var Frihand = L.Control.extend({
    options: { position: 'topleft' },
    onAdd: function () {
      var d = L.DomUtil.create('div', 'leaflet-bar leaflet-control rd-frihand');
      knapp = L.DomUtil.create('a', '', d);
      knapp.href = '#'; knapp.title = 'Rita en yta med frihand: håll ned musknappen eller fingret och dra runt området';
      knapp.textContent = 'Frihand';
      L.DomEvent.disableClickPropagation(d);
      L.DomEvent.on(knapp, 'click', function (e) { L.DomEvent.preventDefault(e); vaxla(!aktiv); });
      return d;
    }
  });
  map.addControl(new Frihand());

  function latlng(e) { return map.mouseEventToLatLng(e); }

  kontainer.addEventListener('pointerdown', function (e) {
    if (!aktiv || (e.button !== undefined && e.button !== 0)) return;
    if (e.target.closest && e.target.closest('.leaflet-control')) return;
    ritar = true; punkter = [latlng(e)];
    linje = L.polyline(punkter, { color: '#e2a855', weight: 3, dashArray: '4 4', interactive: false }).addTo(map);
    try { kontainer.setPointerCapture(e.pointerId); } catch (err) {}
    e.preventDefault();
  }, true);

  kontainer.addEventListener('pointermove', function (e) {
    if (!ritar) return;
    var p = latlng(e), sist = punkter[punkter.length - 1];
    if (map.latLngToContainerPoint(p).distanceTo(map.latLngToContainerPoint(sist)) < 3) return;
    punkter.push(p); linje.setLatLngs(punkter);
  }, true);

  kontainer.addEventListener('pointerup', function (e) {
    if (!ritar) return;
    ritar = false;
    var pp = punkter.slice();
    if (linje) { map.removeLayer(linje); linje = null; }
    // Förenkla linjen (några pixlar) så att ytan inte får tusentals hörn
    var pix = pp.map(function (p) { return map.latLngToLayerPoint(p); });
    var enkel = L.LineUtil.simplify(pix, 2).map(function (q) { return map.layerPointToLatLng(q); });
    if (enkel.length < 3) return;       // ett klick eller en kort sträcka ger ingen yta
    var yta = L.polygon(enkel, ytstil);
    grupp.addLayer(yta);
    laggTill(yta);
    vaxla(false);
  }, true);
}
)-----"

# -----------------------------------------------------------------------------
# 1. Hjälpfunktioner (utan Shiny, går att testa fristående)
# -----------------------------------------------------------------------------

# Gör om ett namn till en kod: gemener, å/ä/ö -> a/a/o, allt annat än a-z och 0-9 blir _
skapa_slug <- function(x, tom = "omrade") {
  x <- tolower(trimws(as.character(x)))
  x <- chartr("åäöéèü", "aaoeeu", x)
  x <- gsub("[^a-z0-9]+", "_", x)
  x <- gsub("^_+|_+$", "", x)
  ifelse(nzchar(x), x, tom)
}

# Filnamn: behåller bokstäver (även å/ä/ö), siffror, understreck och bindestreck
skapa_filnamn <- function(x, tom = "eget_omrade") {
  x <- trimws(as.character(x))
  x <- gsub("[^[:alnum:]_ -]", "_", x)
  x <- gsub("\\s+", "_", x)
  x <- gsub("^[_ .-]+|[_ .-]+$", "", x)
  if (!nzchar(x)) tom else x
}

# En ring ur GeoJSON-koordinater (lista av [lon, lat]) -> matris med slutna koordinater
.skapa_ring <- function(ring) {
  m <- do.call(rbind, lapply(ring, function(p) as.numeric(unlist(p))[1:2]))
  if (!isTRUE(all(m[1, ] == m[nrow(m), ]))) m <- rbind(m, m[1, ])
  m
}

# Ett GeoJSON-objekt från ritverktyget (feature) -> sfg-polygon i WGS 84, eller NULL om det inte är en yta
skapa_feature_till_sfg <- function(feature) {
  g <- feature$geometry
  if (is.null(g) || is.null(g$type)) return(NULL)
  if (identical(g$type, "Polygon")) {
    return(sf::st_polygon(lapply(g$coordinates, .skapa_ring)))
  }
  if (identical(g$type, "MultiPolygon")) {
    return(sf::st_multipolygon(lapply(g$coordinates, function(p) lapply(p, .skapa_ring))))
  }
  NULL
}

# Bygger sf-objektet som exporteras.
#   geometrier  lista med sfg-ytor i WGS 84
#   namn        områdets namn
#   tolkning    "ett"   = alla ytor slås ihop till ett (flerdelat) område
#               "flera" = varje yta är ett eget område: Namn 1, Namn 2, ...
#   crs         koordinatsystem i filen (3006 eller 4326)
# Returnerar list(data, overlapp, yta_km2).
skapa_bygg_omrade <- function(geometrier, namn, tolkning = c("ett", "flera"), crs = 3006) {
  tolkning <- match.arg(tolkning)
  stopifnot(length(geometrier) >= 1)
  g <- sf::st_sfc(unname(geometrier), crs = 4326)
  g <- sf::st_transform(sf::st_make_valid(g), 3006)
  if (tolkning == "ett") g <- sf::st_union(g)
  if (any(sf::st_geometry_type(g) == "GEOMETRYCOLLECTION")) g <- sf::st_collection_extract(g, "POLYGON")
  g <- sf::st_cast(g, "MULTIPOLYGON")

  n <- length(g)
  namn <- trimws(namn)
  namn_ut <- if (n == 1) namn else paste(namn, seq_len(n))
  koder <- make.unique(skapa_slug(namn_ut), sep = "_")
  yta <- round(as.numeric(sf::st_area(g)) / 1e6, 3)

  # Överlapp mellan egna områden (bara aktuellt när ytorna är separata områden)
  overlapp <- FALSE
  if (n > 1) {
    for (i in seq_len(n - 1)) for (j in (i + 1):n) {
      a <- suppressWarnings(sf::st_intersection(g[i], g[j]))
      if (length(a) && sum(as.numeric(sf::st_area(a))) > 1) overlapp <- TRUE
    }
  }

  ut <- sf::st_sf(omrade = koder, namn = namn_ut, yta_km2 = yta, geometry = g)
  if (!identical(as.integer(crs), 3006L)) ut <- sf::st_transform(ut, as.integer(crs))
  list(data = ut, overlapp = overlapp, yta_km2 = yta)
}

# -----------------------------------------------------------------------------
# 2. Gränssnitt: en flik som ligger i tabsetPanel(id = "flikval")
# -----------------------------------------------------------------------------
skapa_omrade_ui <- function() {
  tabPanel("Skapa område",
           tags$style(HTML("
      /* Varningsruta: röd används bara för varningar */
      .rd-varning { border-left: 5px solid #c8102e; background: #fdecee; color: #424242;
        padding: 12px 16px; margin: 14px 0; border-radius: 4px; line-height: 1.5; }
      .rd-varning strong { color: #c8102e; }
      .rd-varning--liten { padding: 8px 12px; margin: 10px 0; font-size: 0.9rem; }
      .rd-skapa-steg { margin: 6px 0 4px 0; padding-left: 20px; }
      .rd-skapa-steg li { margin-bottom: 3px; }
      .rd-skapa-sida .form-group { margin-bottom: 12px; }
      .rd-skapa-sida .btn { margin-top: 4px; }
      /* Kontrollerna på den här fliken använder appens standardblå, så att val och knappar syns mot den gula fliken */
      .rd-skapa { --rd-primary: #158daf; --rd-primary-light: #eaf5f9; --rd-fliktext: #fff; }
      .rd-skapa input[type=radio], .rd-skapa input[type=checkbox] { accent-color: #158daf; }
      /* Kartans lagerruta (Kommungränser) och knappar i kartan följer också standardblå */
      .rd-skapa .leaflet-control-layers input { accent-color: #158daf; }
    ")),
    div(class = "rd-card rd-card--app rd-skapa",
        h2("Skapa eget område"),
        div(class = "rd-subtitle",
            "Rita ett eget geografiskt område i kartan och hämta det som en GeoPackage-fil."),
        if (!SKAPA_EXPORT_AKTIV)
          div(class = "rd-varning", role = "alert",
              tags$strong("Funktionen är avstängd i nuläget. "),
              "Det går inte att skapa och hämta egna områden just nu. Du kan titta i kartan, men filen kan inte hämtas."),
        div(class = "rd-varning", role = "alert",
            tags$strong("Välj inte för små områden. "),
            "Statistik för ett eget område måste röjandegranskas innan den kan redovisas. Är området litet, med få invånare, ",
            "blir statistiken svår eller omöjlig att ta fram: många värden döljs, andelar blir osäkra och ett mycket litet område ",
            "kan inte redovisas alls. Rita hellre större sammanhängande områden, till exempel flera grannbyar eller bostadsområden ",
            "tillsammans. Är du osäker, kontakta Samhällsanalys innan du går vidare."),
        fluidRow(
          column(8,
                 leafletOutput("skapa_karta", height = "600px"),
                 div(class = "rd-notis",
                     "Använd ritverktygen uppe till vänster i kartan: månghörningen ritar en yta, fyrkanten ritar en rektangel, ",
                     "pennan redigerar och papperskorgen tar bort. Knappen Frihand ritar en yta när du drar runt området med musen eller fingret. ",
                     "Verktygens hjälptexter är på engelska. ",
                     "Kommungränserna visas som grå linjer och kan slås av och på i rutan uppe till höger i kartan. ",
                     "Knappen med fyra pilar maximerar kartan, och Esc tar dig tillbaka.")),
          column(4, class = "rd-skapa-sida",
                 tags$ol(class = "rd-skapa-steg",
                         tags$li("Rita en eller flera ytor i kartan. Flera ytor slås ihop till ett område."),
                         tags$li("Skriv ett namn på området."),
                         tags$li("Hämta filen.")),
                 textInput("skapa_namn", "Namn på området", value = "", width = "100%",
                           placeholder = "Till exempel Norra Mora"),
                 radioButtons("skapa_crs", "Koordinatsystem i filen",
                              choices = c("SWEREF 99 TM (EPSG:3006)" = "3006", "WGS 84 (EPSG:4326)" = "4326"),
                              selected = "3006"),
                 uiOutput("skapa_status"),
                 uiOutput("skapa_nedladdning"),
                 actionButton("skapa_rensa", "Rensa alla ytor", width = "100%")
          )
        )
    )
  )
}

# -----------------------------------------------------------------------------
# 3. Serverlogik
# -----------------------------------------------------------------------------
skapa_omrade_server <- function(input, output, session) {
  ytor <- reactiveValues(lista = list())   # ritade ytor, nyckel = ytans id i kartan

  # Kommunerna (appdata$kommun) i WGS 84, ritas som gränslinjer som kan slås av och på i kartans lagerruta
  # Lantmäteriets kommungränser (lan_lm) används om de lästes in, annars SCB:s (appdata$kommun).
  # Linjerna förenklas något (10 m) så att kartan går snabbt att rita.
  kommun_kalla <- if (!is.null(appdata$kommun_lm)) "Lantmäteriet" else "SCB"
  kommun <- tryCatch({
    kk <- if (!is.null(appdata$kommun_lm)) appdata$kommun_lm else appdata$kommun
    k <- sf::st_zm(kk)[c("kommunkod", "kommunnamn")]
    k <- sf::st_simplify(sf::st_transform(k, 3006), preserveTopology = TRUE, dTolerance = 10)
    k <- sf::st_transform(k, 4326)
    k$kommunkod <- as.character(k$kommunkod)
    if (nrow(k)) k else NULL
  }, error = function(e) NULL)

  # Kartans utgångsläge: Dalarna (distrikten, annars kommunerna), eller en fast vy
  ram <- tryCatch(as.list(sf::st_bbox(sf::st_transform(appdata$distrikt, 4326))), error = function(e) NULL)
  if (is.null(ram) && !is.null(kommun)) ram <- as.list(sf::st_bbox(kommun))

  output$skapa_karta <- renderLeaflet({
    validate(need(requireNamespace("leaflet.extras", quietly = TRUE),
                  "Paketet leaflet.extras behöver installeras för att kunna rita i kartan."))
    k <- leaflet(options = leafletOptions(minZoom = 5, zoomSnap = 0.1))
    # OpenStreetMaps färgkarta som bakgrund
    k <- addTiles(k, urlTemplate = "https://tile.openstreetmap.org/{z}/{x}/{y}.png",
                  attribution = "&copy; <a href='https://www.openstreetmap.org/copyright'>OpenStreetMap</a>-bidragsgivare")
    if (!is.null(kommun))
      k <- k |>
      addPolygons(data = kommun, group = "Kommungränser", fill = FALSE, weight = 1.2,
                  color = "#424242", opacity = 0.9, options = pathOptions(interactive = FALSE)) |>
      # Rutan i kartan där kommungränserna kryssas i och ur
      addLayersControl(overlayGroups = "Kommungränser", position = "topright",
                       options = layersControlOptions(collapsed = FALSE))
    # Knapp för att maximera kartan (helskärm), om den finns i installerad version av leaflet.extras
    if ("addFullscreenControl" %in% getNamespaceExports("leaflet.extras"))
      k <- leaflet.extras::addFullscreenControl(k, position = "topleft")
    form <- leaflet.extras::drawShapeOptions(color = "#e2a855", fillColor = "#ffd378", fillOpacity = 0.4, weight = 2)
    k <- leaflet.extras::addDrawToolbar(
      k, targetGroup = "skapade",
      polylineOptions = FALSE, markerOptions = FALSE, circleOptions = FALSE, circleMarkerOptions = FALSE,
      polygonOptions = leaflet.extras::drawPolygonOptions(showArea = FALSE, shapeOptions = form),
      rectangleOptions = leaflet.extras::drawRectangleOptions(shapeOptions = form),
      editOptions = leaflet.extras::editToolbarOptions(edit = TRUE, remove = TRUE))
    k <- if (!is.null(ram)) fitBounds(k, ram$xmin, ram$ymin, ram$xmax, ram$ymax)
    else setView(k, lng = 14.9, lat = 61.1, zoom = 7)
    htmlwidgets::onRender(k, SKAPA_FRIHAND_JS)
  })

  nyckel <- function(f) as.character(f$properties$`_leaflet_id` %||% NA)

  observeEvent(input$skapa_karta_draw_new_feature, {
    f <- input$skapa_karta_draw_new_feature
    g <- tryCatch(skapa_feature_till_sfg(f), error = function(e) NULL)
    if (!is.null(g)) ytor$lista[[nyckel(f)]] <- g
  })
  observeEvent(input$skapa_karta_draw_edited_features, {
    for (f in input$skapa_karta_draw_edited_features$features) {
      g <- tryCatch(skapa_feature_till_sfg(f), error = function(e) NULL)
      if (!is.null(g)) ytor$lista[[nyckel(f)]] <- g
    }
  })
  observeEvent(input$skapa_karta_draw_deleted_features, {
    for (f in input$skapa_karta_draw_deleted_features$features) ytor$lista[[nyckel(f)]] <- NULL
  })
  # Ögonblicksbilden från kartan (alla ytor som finns just nu) är den som gäller. Den skickas vid varje
  # ritning, redigering, borttagning och rensning, och ersätter listan, så att resultatet inte beror på ordningen.
  observeEvent(input$skapa_karta_ytor, {
    ny <- list()
    for (f in input$skapa_karta_ytor$features) {
      g <- tryCatch(skapa_feature_till_sfg(f), error = function(e) NULL)
      if (!is.null(g)) ny[[nyckel(f)]] <- g
    }
    ytor$lista <- ny
  })
  # Rensa: ytor som ritats med ritverktyget ligger i en FeatureGroup i webbläsaren som leafletProxy
  # clearGroup() inte når, så ytorna tas bort av JavaScriptet i kartan (handlaren skapa_rensa).
  observeEvent(input$skapa_rensa, {
    session$sendCustomMessage("skapa_rensa", list(id = "skapa_karta"))
    ytor$lista <- list()
  })

  # Det som exporteras. status: "ingen_yta", "saknar_namn", "ok" eller "fel"
  bygget <- reactive({
    if (!length(ytor$lista)) return(list(status = "ingen_yta"))
    namn <- substr(trimws(input$skapa_namn %||% ""), 1, 60)
    if (!nzchar(namn)) return(list(status = "saknar_namn"))
    tryCatch({
      b <- skapa_bygg_omrade(unname(ytor$lista), namn,
                             tolkning = "ett", crs = as.integer(input$skapa_crs %||% 3006))
      b$status <- "ok"; b$namn <- namn
      b
    }, error = function(e) list(status = "fel", meddelande = conditionMessage(e)))
  })

  output$skapa_status <- renderUI({
    b <- bygget()
    antal <- length(ytor$lista)
    if (b$status == "ingen_yta") return(div(class = "rd-notis", "Inga ytor ritade än."))
    rad <- div(class = "rd-notis", sprintf("Ytor: %d.", antal))
    if (b$status == "saknar_namn")
      return(tagList(rad, div(class = "rd-notis", "Skriv ett namn på området för att kunna hämta filen.")))
    if (b$status == "fel")
      return(tagList(rad, div(class = "rd-varning rd-varning--liten", "Ytorna kunde inte göras om till ett område. Rita om dem.")))
    tot <- sum(b$yta_km2)
    rad <- div(class = "rd-notis", sprintf("Ytor: %d. Total yta: %s km².", antal,
                                           format(round(tot, 2), decimal.mark = ",")))
    varna_liten <- SKAPA_VARNA_UNDER_KM2 > 0 && any(b$yta_km2 < SKAPA_VARNA_UNDER_KM2)
    tagList(
      rad,
      if (varna_liten)
        div(class = "rd-varning rd-varning--liten", role = "alert",
            tags$strong("Mycket liten yta. "),
            "Minst ett område är under ", format(SKAPA_VARNA_UNDER_KM2, decimal.mark = ","),
            " km². Statistiken kan bli svår att ta fram med hänsyn till röjandegranskningen. Överväg ett större område."))
  })

  # Knappen visas först när det finns något att hämta
  output$skapa_nedladdning <- renderUI({
    b <- bygget()
    if (SKAPA_EXPORT_AKTIV && identical(b$status, "ok"))
      downloadButton("skapa_ladda_ner", "Hämta som GeoPackage", class = "btn-primary", style = "width: 100%;")
    else
      tags$button(type = "button", class = "btn btn-default", disabled = "disabled", style = "width: 100%;",
                  "Hämta som GeoPackage")
  })

  output$skapa_ladda_ner <- downloadHandler(
    filename = function() paste0(skapa_filnamn(input$skapa_namn), ".gpkg"),
    content = function(file) {
      req(SKAPA_EXPORT_AKTIV)   # avstängd: ingen fil lämnas ut
      b <- bygget()
      req(identical(b$status, "ok"))
      tmp <- tempfile(fileext = ".gpkg")
      on.exit(unlink(tmp), add = TRUE)
      sf::st_write(b$data, tmp, layer = skapa_slug(b$namn), driver = "GPKG", quiet = TRUE)
      file.copy(tmp, file, overwrite = TRUE)
    },
    contentType = "application/geopackage+sqlite3")
}
