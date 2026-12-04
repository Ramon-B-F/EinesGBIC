
obtmapabase <- function(Capa, ExtMarge=1.5, Prop= c("1:1","4:3","3:2","16:9" ),Mapa=c("Sat","Urb","Pol","Hib","Sim")){


  #' @title  Obtenir Mapa Base
  #'
  #' Obtenir un mapa satèl·lit raster pel fons del nostre mapa.
  #'
  #' @param Capa Capa amb l'extensio de la cual volem el mapa.
  #' @param ExtMarge Els marges al voltant de la nostra capa són regulables en prop del marge més extens.
  #' @param Prop Proporció de la imatege final: 1:1; 4:3; 3:2; 16:9.
  #' @param Mapa "Sat" per mapa ortofoto, "Urb" per a mapa urbà, "Pol" per mapa politic o "Hib" per hivrida del ICGC.
  #?




  #Creem el servidor hibrid

  hibrid <- maptiles::create_provider( name = "icgc_orto_hibrida",
                           url ="https://geoserveis.icgc.cat/servei/catalunya/mapa-base/wmts/orto-hibrida/MON3857NW/{z}/{x}/{y}.png",
                           citation  = "Institut Cartogràfic i Geològic de Catalunya" )
  #Creem el servidor simlplificada
  simplificada <- maptiles::create_provider(name = "Capa mapa base simplificada rasteritzada",
                                    url <- "https://geoserveis.icgc.cat/servei/catalunya/mapa-base/wmts/simplificat/{z}/{x}/{y}.png",
                                    citation = "Institut Cartogràfic i Geològic de Catalunya")



  proveidors <- list(
    Hib = hibrid,  # El proveïdor personalitzat icgc
    Sim = simplificada,
    Urb = "OpenStreetMap",
    Pol = "CartoDB.Positron",
    Sat = "Esri.WorldImagery"
  )
  #projectem la capa
  if (terra::crs(Capa)!="EPSG:25831") {
    Capa <- terra::project(Capa,"EPSG:25831")
  }

  limits <- terra::ext(Capa)%>%
    as.vector()
  #Calculs per fer el marge del mapa

  marge <- max(c(limits[2]-limits[1],limits[4]-limits[3]))#el costat més gran s'utilitza per fer el marge per fer-ho quadrat
  marge2 <-  min(c(limits[2]-limits[1],limits[4]-limits[3]))#el costat més mes petit per compravar que queda tot dins


  B <- (marge/2)*ExtMarge #extensio llarga dels poligons x el marge desitjat
  Amp <- (limits[2]-limits[1])/2 #distancia entre el centre de x fins el limit x dels poligos
  Alç <- (limits[4]-limits[3])/2#distancia entre el centre de y fins el limit y dels poligos
  Dx <- B-Amp #diferencia entre el marge definit i l'extensio x dels poligons
  Dy <- (B*dplyr::case_when(
    Prop == "1:1" ~ 1,
    Prop=="4:3" ~ 3/4,
    Prop=="3:2" ~ 2/3,
    Prop=="16:9" ~ 9/16
  ))-Alç #alçada segons l'amplada



  if(limits[4]-limits[3]> (limits[4]+(Dy))-(limits[3]-(Dy))){
    Dy <- B-Alç #diferencia entre el marge definit i l'extensio x dels poligons
    Dx <- (B*dplyr::case_when(
      Prop == "1:1" ~ 1,
      Prop=="4:3" ~ 4/3,
      Prop=="3:2" ~ 3/2,
      Prop=="16:9" ~ 16/9
    ))-Amp #ampñada segons l'alçada
  }
  #
  #

  extensio_utm <- terra::ext(x=c(limits[1]-Dx,limits[2]+Dx,limits[3]-(Dy),limits[4]+(Dy)))


  #Per descarregar el mapa raster de fons

  extensio_pol <- terra::as.polygons(extensio_utm)
  terra::crs(extensio_pol) <- "EPSG:32631"
  extensio_latlon<- terra::project(extensio_pol,"EPSG:4326")

  mapa_raster <- maptiles::get_tiles(x = extensio_latlon,
                           provider = proveidors[[Mapa]],
                           zoom =
                             dplyr::case_when( #zoom adecuat a la dimensió del mapa
                               marge < 500 ~20,
                               marge >= 500 & marge < 1000 ~ 19,
                               marge >= 1000 & marge < 2000 ~ 18,
                               marge >= 2000 & marge < 4000 ~ 17,
                               marge >= 4000 & marge < 7500 ~ 16,
                               marge >= 7500 & marge < 17500 ~ 15,
                               marge >=17500 & marge < 35000 ~ 14,
                               marge >= 35000 & marge < 75000 ~ 13,
                               marge >= 75000 & marge < 125000 ~ 12,
                               marge >= 125000 & marge < 250000 ~ 11,
                               T~5)-ifelse(Mapa %in% c("Hib","Sim"),1,0),
                           crop = T
  )

  return(mapa_raster)

}
