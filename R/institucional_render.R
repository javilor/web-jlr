`%||%` <- function(x, y) if (is.null(x) || length(x) == 0 || is.na(x[1])) y else x

render_trayectoria_institucional <- function(items) {
  if (length(items) == 0) return(invisible(NULL))
  esc <- htmltools::htmlEscape
  cat('<section class="trayectoria-institucional" aria-labelledby="trayectoria-title">')
  cat('<h2 id="trayectoria-title">Trayectoria institucional</h2>')
  cat('<p class="trayectoria-intro">Responsabilidades en la administración pública, la universidad y las organizaciones profesionales.</p>')
  cat('<div class="trayectoria-list">')
  for (it in items) {
    cargo <- as.character(it$cargo %||% "")
    entidad <- as.character(it$entidad %||% "")
    periodo <- as.character(it$periodo %||% "")
    categoria <- as.character(it$categoria %||% "")
    descripcion <- as.character(it$descripcion %||% "")
    logo <- as.character(it$logo %||% "")
    cat(sprintf('<article class="trayectoria-item%s">', if (nzchar(logo)) " trayectoria-item--logo" else ""))
    cat(sprintf('<div class="trayectoria-periodo">%s</div>', esc(periodo)))
    cat('<div class="trayectoria-body">')
    if (nzchar(categoria)) cat(sprintf('<div class="trayectoria-categoria">%s</div>', esc(categoria)))
    cat(sprintf('<h3 class="trayectoria-cargo">%s</h3>', esc(cargo)))
    if (nzchar(entidad) || nzchar(logo)) {
      cat('<div class="trayectoria-institucion">')
      if (nzchar(logo)) cat(sprintf('<img class="trayectoria-logo" src="%s" alt="Logo de %s" loading="lazy">', esc(logo, attribute = TRUE), esc(entidad, attribute = TRUE)))
      if (nzchar(entidad)) cat(sprintf('<div class="trayectoria-entidad">%s</div>', esc(entidad)))
      cat('</div>')
    }
    if (nzchar(descripcion)) cat(sprintf('<p class="trayectoria-descripcion">%s</p>', esc(descripcion)))
    cat('</div></article>')
  }
  cat('</div></section>')
  invisible(NULL)
}

