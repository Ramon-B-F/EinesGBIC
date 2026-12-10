
SIGPAC <-  function(referencia,marge=1.2,any=year(Sys.time())-1){


  #' @title  Descarregar la capa SIGPAC d'una zona concreta de catalunya
  #'
  #' La funció retorna un spatvector de amb la capa sigpac de la zona i anys escollits
  #' @param referencia Spatvector o Spatraster. Capa de eferencia per obtenir la extensió Ha d'estar en "EPSG:25831.
  #' @param marge Numeric. Vegades més gran que la referencia que colem que sigui las descarrega.
  #' @param any Any de la dun que volem.Any anterior al actula per defecte

  #?

  referencia <- project(referencia,"EPSG:25831")
  bb <- (terra::ext(referencia) * marge )
  bbox <- paste(
    format( bb$xmin,scientific=F),format(bb$ymin,scientific=F),
    format(bb$xmax,scientific=F),format(bb$ymax,scientific=F), #tota l'extensió
    "EPSG:25831",
    sep = ",")

  ANY <- stringr::str_extract(as.character(any),"[:digit:]{2}$")

  sigpac <- terra::vect(
    paste0("https://sig.gencat.cat/ows/AGRICULTURA/wfs?service=WFS&",
           "version=2.0.0&request=GetFeature&",
           "typeNames=AGRICULTURA:SIGPAC_REC",ANY,
           "&outputFormat=application/json&",
           "bbox=",bbox))

  return(sigpac)

}
