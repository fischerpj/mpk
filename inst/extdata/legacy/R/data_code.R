#' kdf_
#' 
#' read cadastre data
#' @export
kdf_ <- function(){
  cadastre_sf <- sf::st_read("inst/extdata/cadastre-34172-parcelles.json") |> 
    rmapshaper::ms_simplify(keep=0.5)
  invisible(cadastre_sf)
}

leaf_ <- function(xsf= kdf_()) {
  leaflet::leaflet() |>
    leaflet::addTiles() |>
    leaflet::addPolygons(data = xsf, color = "gray", weight = 1, fillOpacity = 0.2,
                label = ~paste("Section:", section, "<br>Parcelle:", numero, "<br>Contenance:", contenance))  |>
    leaflet::setView(lng = 3.8777, lat = 43.6119, zoom = 15)
}