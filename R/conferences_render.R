`%||%` <- function(x, y) if (is.null(x)) y else x

normalize_conferences <- function(items) {
  lapply(items, function(x) {
    x$title   <- x$title   %||% ""
    x$year    <- x$year    %||% ""
    x$city    <- x$city    %||% ""
    x$country <- x$country %||% ""
    x$lat     <- x$lat     %||% NA
    x$lon     <- x$lon     %||% NA
    x$role    <- x$role    %||% ""
    x$venue   <- x$venue   %||% ""
    x$link    <- x$link    %||% ""
    x$papers  <- x$papers  %||% list()
    x
  })
}

# Deterministic color from the role text, same trick used in Colegio and
# Medios -- a new role value always gets a consistent color, no editing
# CSS needed.
conf_role_color <- function(role) {
  role_key <- tolower(trimws(role %||% ""))
  if (role_key == "nacional") return("#C9822F")
  if (role_key == "internacional") return("#3D8B7D")
  if (!nzchar(role_key)) return("#7A838A")
  h <- sum(utf8ToInt(role_key)) * 2654435761
  hue <- h %% 360
  sprintf("hsl(%d, 36%%, 42%%)", hue)
}

# If "role" isn't filled in (as in your current conferences.yml, which has
# none), fall back to Nacional/Internacional inferred from "country" --
# the same criteria already used on the Investigación page.
conf_display_type <- function(x) {
  role <- x$role %||% ""
  if (nzchar(role)) return(role)

  country <- tolower(trimws(x$country %||% ""))
  if (country %in% c("spain", "españa", "espana")) "Nacional" else "Internacional"
}

# Filter pills (Todas / Nacional / Internacional, or whatever role
# values exist), placed above the map+list layout.
render_conference_filter <- function(items) {
  types <- unique(vapply(items, conf_display_type, character(1)))
  types <- types[order(types)]

  cat('<div class="conf-filter">')
  cat('<button type="button" class="conf-filter-pill is-active" data-tipo="">Todas</button>')
  for (tt in types) {
    color <- conf_role_color(tt)
    cat(sprintf(
      '<button type="button" class="conf-filter-pill" data-tipo="%s" style="--pill-color:%s">%s</button>',
      htmltools::htmlEscape(slugify_conf(tt)), color, htmltools::htmlEscape(tt)
    ))
  }
  cat('</div>')
}

slugify_conf <- function(x) {
  x <- tolower(x)
  x <- iconv(x, from = "UTF-8", to = "ASCII//TRANSLIT")
  x <- gsub("[^a-z0-9]+", "-", x)
  gsub("(^-|-$)", "", x)
}

render_conference_map <- function(items) {
  valid <- items[vapply(items, function(x) {
    !is.na(as.numeric(x$lat)) && !is.na(as.numeric(x$lon))
  }, logical(1))]
  
  points <- lapply(valid, function(x) {
    list(
      title = x$title,
      year = x$year,
      city = x$city,
      country = x$country,
      lat = as.numeric(x$lat),
      lon = as.numeric(x$lon),
      role = x$role,
      tipo = slugify_conf(conf_display_type(x)),
      venue = x$venue,
      link = x$link,
      papers = I(x$papers)
    )
  })
  
  json <- jsonlite::toJSON(points, auto_unbox = TRUE, null = "null")
  
  cat(sprintf('
<link rel="stylesheet" href="https://unpkg.com/leaflet@1.9.4/dist/leaflet.css">
<link rel="stylesheet" href="https://unpkg.com/leaflet.markercluster@1.5.3/dist/MarkerCluster.css">
<link rel="stylesheet" href="https://unpkg.com/leaflet.markercluster@1.5.3/dist/MarkerCluster.Default.css">
<script src="https://unpkg.com/leaflet@1.9.4/dist/leaflet.js"></script>
<script src="https://unpkg.com/leaflet.markercluster@1.5.3/dist/leaflet.markercluster.js"></script>
<div id="conference-map"></div>
<script>
document.addEventListener("DOMContentLoaded", () => {
  const points = %s;
  const map = L.map("conference-map", {
    scrollWheelZoom: false
  });
  L.tileLayer("https://{s}.tile.openstreetmap.org/{z}/{x}/{y}.png", {
    maxZoom: 19,
    attribution: "&copy; OpenStreetMap contributors"
  }).addTo(map);

  const clusterGroup = L.markerClusterGroup({
    maxClusterRadius: 40,
    iconCreateFunction: (cluster) => L.divIcon({
      html: `<div style="background:#E07A1F;color:#fff;width:32px;height:32px;border-radius:50%%;display:flex;align-items:center;justify-content:center;font-weight:700;font-size:12px;border:2px solid #fff;box-shadow:0 1px 4px rgba(0,0,0,.3);">${cluster.getChildCount()}</div>`,
      className: "",
      iconSize: [32, 32]
    })
  });
  map.addLayer(clusterGroup);

  const markers = [];
  points.forEach(p => {
    const papersArr = Array.isArray(p.papers) ? p.papers : (p.papers ? [p.papers] : []);
    const papersHtml = papersArr.length
      ? `<br>` + papersArr.map(t => `&bull; ${t}`).join("<br>")
      : "";
    const popup = `
      <strong>${p.title}</strong><br>
      ${p.city}, ${p.country}<br>
      ${p.year}
      ${p.venue ? `<br><em>${p.venue}</em>` : ""}
      ${p.role ? `<br>${p.role}` : ""}
      ${papersHtml}
      ${p.link ? `<br><a href="${p.link}" target="_blank" rel="noopener">Más información</a>` : ""}
    `;
    const marker = L.circleMarker([p.lat, p.lon], {
      radius: 6,
      color: "#E07A1F",
      weight: 1,
      fillColor: "#E07A1F",
      fillOpacity: 0.85
    }).bindPopup(popup);
    marker.tipo = p.tipo;
    markers.push(marker);
  });
  clusterGroup.addLayers(markers);

  function visibleMarkers() {
    return markers.filter(m => clusterGroup.hasLayer(m));
  }
  function fitToVisible() {
    const visible = visibleMarkers();
    if (visible.length > 0) {
      const group = L.featureGroup(visible);
      map.fitBounds(group.getBounds(), { padding: [35, 35], maxZoom: 6 });
    } else {
      map.setView([40, 0], 2);
    }
  }
  fitToVisible();
  setTimeout(() => {
    map.invalidateSize();
  }, 200);

  window.conferenceMapFilter = (tipo) => {
    markers.forEach(m => {
      const show = !tipo || m.tipo === tipo;
      const has = clusterGroup.hasLayer(m);
      if (show && !has) clusterGroup.addLayer(m);
      if (!show && has) clusterGroup.removeLayer(m);
    });
    fitToVisible();
  };
});
</script>
', json))
}

render_conference_list <- function(items) {
  items <- items[order(
    vapply(items, function(x) as.numeric(x$year), numeric(1)),
    decreasing = TRUE
  )]
  
  years <- unique(vapply(items, function(x) as.character(x$year), character(1)))
  
  cat('<div class="conf-list">')
  
  for (yy in years) {
    cat(sprintf(
      '<div class="conf-year-group"><div class="conf-year-heading">%s</div>',
      htmltools::htmlEscape(yy)
    ))
    
    sub <- items[vapply(items, function(x) as.character(x$year) == yy, logical(1))]
    
    for (x in sub) {
      display_type <- conf_display_type(x)
      color <- conf_role_color(display_type)

      cat(sprintf('<div class="conf-item" data-tipo="%s" style="border-left-color:%s">', htmltools::htmlEscape(slugify_conf(display_type)), color))
      
      cat('<div class="conf-content">')

      cat(sprintf(
        '<span class="conf-role-badge" style="color:%s;background:%s1A">%s</span>',
        color, color, htmltools::htmlEscape(display_type)
      ))
      
      cat(sprintf(
        '<div class="conf-title">%s</div>',
        htmltools::htmlEscape(x$title)
      ))
      
      cat(sprintf(
        '<div class="conf-meta">%s, %s%s</div>',
        htmltools::htmlEscape(x$city),
        htmltools::htmlEscape(x$country),
        if (nzchar(x$venue)) paste0(" · ", htmltools::htmlEscape(x$venue)) else ""
      ))
      
      if (length(x$papers) > 0) {
        cat('<ul class="conf-papers">')
        for (p in x$papers) {
          cat(sprintf('<li>%s</li>', htmltools::htmlEscape(p)))
        }
        cat('</ul>')
      }
      
      if (nzchar(x$link)) {
        cat(sprintf(
          '<a class="conf-link" href="%s" target="_blank" rel="noopener" style="color:%s">Más información</a>',
          htmltools::htmlEscape(x$link), color
        ))
      }
      
      cat('</div>')
      cat('</div>')
    }
    
    cat('</div>')
  }
  
  cat('</div>')
}
