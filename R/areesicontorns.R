areesicontorns <-  function(AKDE,percentils,unitats){

  #' @title  Obtenir Arees i contorns de un kernell
  #'
  #' La funció retorna una llista amb dos elementsa partir del model kerenell, $areas = les arees dels percentils desitajats i $contorns = poligons vectorials en SpatVector en "EPSG:25831"
  #'
  #' @param AKDE Model kernell autocorrelacionat del qual volem obtenir els poligons i arees.
  #' @param percentils Percentils que volem extreure. Ha de ser una concatenació en forma de tant per 1.
  #' @param unitats Unitas amb les que volem l'area. Pot ser: "km", "ha", "m".

  #?


  pols <- list()
  for (p in percentils) {
    pols[paste(p)] <-  ctmm::as.sf(AKDE,level.UD=p, level=p) %>%
      tidyterra::as_spatvector() %>%
      tidyterra::filter(str_detect(name, "est"))

  }

   polsUTM <-  purrr::map(.x = pols,.f = terra::project,"EPSG:25831") %>%
     purrr::map(terra::aggregate)

   areas <- map(pols, expanse , unit = unitats ) %>%
     map2(.,as.character(percentils), cbind )%>%
     map( as_tibble)%>%
     list_rbind() %>%
     pivot_wider(names_from = "V2", values_from = "V1")



  list( contorns=polsUTM, areas=areas)


}
