##' @title grab `tibble`'s by name from a `aniMotum` model object
##'
##' @description `grab()` lets you obtain `fitted`, `predicted`, `rerouted` or 
##' `data` `tibble`'s from a compound `tibble` created when fitting to multiple 
##' individual data sets. The specified `tibble`'s are appended to a single output
##' `tibble`.
##'
##' @param x a `aniMotum` `ssm_df` or `mpm_df` model object
##' @param what the tibble to be grabbed; either `fitted`, `predicted`, 
##' `rerouted` (`ssm_df` only), or `data` (single letters can be used).
##' @param as_sf logical; if FALSE (default) then return a `tibble` with 
##' un-projected longlat coordinates, otherwise return an `sf tibble`. Ignored 
##' if x is an `mpm` model object.
##' @param normalise logical; if output includes a move persistence estimate, 
##' should `g` (the move persistence index) be normalised to have minimum = 0 and 
##' maximum = 1 (default = FALSE). Note, this normalisation is not applied to the 
##' standard errors of the move persistence estimates (`g.se`; `logit_g.se` in
##' fits made before aniMotum 1.3-1).
##' @param group logical; should `g` be normalised among individuals as a group, 
##' a 'relative g', or to individuals separately to highlight regions of lowest 
##' and highest move persistence along single tracks (default = FALSE).
##' @param units units of the projected output, for `ssm_df` fits: `"input"`
##' (default) or `"km"`. The SSMs are always fitted in km. With `"input"`,
##' a fit to projected data supplied in m (an `sf` object with a projected
##' `crs` in m, or `x,y` coordinates, which are taken to be Mercator in m) is
##' returned in the `crs` of those data, so `x`, `y` and the geometry are in
##' m, as are `x.se`, `y.se`, and the velocities and speeds (`u`, `v`, `u.se`,
##' `v.se`, `s`, `s.se`) per hour. Otherwise, and with `"km"`, the output is in
##' km. Ignored for `mpm_df` objects, and for fits made before aniMotum
##' recorded the input projection.
##'
##' @details if multiple `ssm_df` model objects are present in `x`, `as_sf = TRUE`,
##' and at least 1 estimated track has a coordinate reference system (`crs`) with
##' longitude centered on 180 (e.g. a track straddling -180,180) then all tracks
##' will be re-projected to that `crs`. 
##' 
##' @return a `tibble` with all individual `tibble`'s appended
##'
##' @importFrom sf st_crs st_coordinates st_transform st_geometry st_as_sf st_set_crs
##' @importFrom dplyr group_by mutate ungroup bind_rows
##' @importFrom tibble as_tibble
##'
##' @examples
##' ## generate an ssm fit object
##' xs <- fit_ssm(ellie, spdf=FALSE, model = "rw", time.step=24, control = ssm_control(verbose = 0))
##' 
##' ## grab predicted values as an un-projected tibble
##' preds <- grab(xs, what = "predicted")
##' 
##' @export
##' @md

grab <- function(x, what = "fitted", as_sf = FALSE, normalise = FALSE, group = FALSE,
                 units = c("input", "km")) {

  what <- match.arg(what, choices = c("fitted","predicted","rerouted","data"))
  units <- match.arg(units)

  if(!any(inherits(x, "ssm_df"), inherits(x, "mpm_df"), inherits(x, "fG_ssm"), inherits(x, "fG_mpm"))) 
    stop("a aniMotum ssm or mpm model object must be supplied")
  if(!what %in% c("fitted","predicted","rerouted","data"))
    stop("only `fitted`, `predicted`, `rerouted`, or `data` objects can be grabbed from an ssm fit object")
  if(any(inherits(x, "mpm_df"), inherits(x, "fG_mpm")) & what == "predicted")
    stop("predicted values do not exist for `mpm` objects; use what = `fitted` instead")
  if(any(inherits(x, "ssm_df"), inherits(x, "fG_ssm"))) {
    if(any(sapply(x$ssm, function(.) is.na(.$ts))) && what == "predicted")
      stop("\n there are no predicted locations because you used time.step = NA when calling `fit_ssm`. 
           \n Either grab `fitted` values or re-fit with a positive integer value for `time.step`")
  }

  ## coerce old aniMotum classes "fG_ssm" and "fG_mpm" to new classes
  if(inherits(x, "fG_ssm")) class(x)[1] <- "ssm_df"
  if(inherits(x, "fG_mpm")) class(x)[1] <- "mpm_df"
  
  ## jssm_df is a joint (hierarchical) fit. It inherits from ssm_df and its
  ## per-individual states have the same structure, so it is handled here
  ## identically. The fall-through is needed because this switch keys on the
  ## first class, and jssm_df has to sit ahead of ssm_df for summary() and
  ## print() to dispatch to the joint methods.
  switch(class(x)[1],
         jssm_df = ,
         ssm_df = {
           ## remove optimizer crash results from extraction
           nf <- which(!vapply(x$ssm, ssm_fit_complete, logical(1)))
           if (length(nf) > 0) {
             warning(sprintf("%d optimiser crash(es) removed from output, ids: %s",
                             length(nf), paste(x$id[nf], collapse = ", ")),
                     call. = FALSE, immediate. = TRUE)
             x <- x[-nf,]
           }
         
           out_lst <- lapply(x$ssm, function(.) {
             x <-
               switch(
                 what,
                 fitted = .$fitted,
                 predicted = .$predicted,
                 rerouted = .$rerouted,
                 data = .$data
               )
             prj <- st_crs(x)
             xy <- as.data.frame(st_coordinates(x))
             names(xy) <- c("x", "y")
             ll <- st_transform(x, "+proj=longlat +datum=WGS84 +no_defs")
             ll <- as.data.frame(st_coordinates(ll))
             names(ll) <- c("lon", "lat")
             st_geometry(x) <- NULL
             cbind(x, xy, ll)
           })
          
           if (as_sf) {
             ## get crs from fit object x, allow for different crs' among individuals to handle -180,180; 0,360 wrapping
             prj <- lapply(x$ssm, function(.)
               switch(
                 what,
                 fitted = st_crs(.$fitted),
                 predicted = st_crs(.$predicted),
                 rerouted = st_crs(.$rerouted),
                 data = st_crs(.$data)
               ))

             if (nrow(x) > 1) {
               ## test if prj's are all identical
               tmp <- sapply(prj, function(.)
                 .[[1]])
               test <- sapply(2:length(tmp), function(i) {
                 identical(tmp[i - 1], tmp[i])
               })
               if (!any(test)) {
                 pos <- grep("lon_0=180", tmp)
                 if (length(pos) == 0) {
                   pos <- 1
                 } else {
                   cat(
                     "At least 1 model fit has locations centred on lon = 180, reprojecting all locations to that crs\n"
                   )
                 }
                 out <- lapply(1:length(out_lst), function(i) {
                   st_as_sf(out_lst[[i]], coords = c("lon", "lat")) %>%
                     st_set_crs("+proj=longlat +datum=WGS84 +no_defs") %>%
                     st_transform(prj[[pos[1]]]) #just use wkt from first lon_0=180 projected track
                 })
                 out <- bind_rows(out)
                 
               } else if (any(test)) {
                 out <- lapply(1:length(out_lst), function(i) {
                   if(nrow(out_lst[[i]]) >= 1){
                    st_as_sf(out_lst[[i]], coords = c("lon", "lat")) |>
                      st_set_crs("+proj=longlat +datum=WGS84 +no_defs") |>
                       st_transform(prj[[1]])
                   }
                 })
                 out <- bind_rows(out)
                 
               }
             } else if (nrow(x) == 1) {
               out <- st_as_sf(out_lst[[1]], coords = c("lon", "lat")) |>
                 st_set_crs("+proj=longlat +datum=WGS84 +no_defs") |>
                 st_transform(prj[[1]])
             }
             
             if (what %in% c("fitted","predicted")) {
               out <- switch(
                 x$ssm[[1]]$pm,
                 rw = {
                   if("gap_flag" %in% names(out)) {
                      out[, c("id", "date", "x.se", "y.se", "gap_flag", "geometry")]
                   } else {
                     out[, c("id", "date", "x.se", "y.se", "geometry")]
                   }
                   },
                 jcrw = ,
                 ou = ,
                 crw = {
                   ## deal w fit objects from <= 0.6-9, which don't contain s, s.se
                   if (all(c("s", "s.se") %in% names(out))) {
                     if ("gap_flag" %in% names(out)) {
                       out[, c(
                         "id",
                         "date",
                         "u",
                         "v",
                         "u.se",
                         "v.se",
                         "x.se",
                         "y.se",
                         "s",
                         "s.se",
                         "gap_flag",
                         "geometry"
                       )]
                     } else {
                       out[, c("id",
                               "date",
                               "u",
                               "v",
                               "u.se",
                               "v.se",
                               "x.se",
                               "y.se",
                               "s",
                               "s.se",
                               "geometry")]
                     }
                   } else {
                     if ("gap_flag" %in% names(out)) {
                     out[, c("id",
                             "date",
                             "u",
                             "v",
                             "u.se",
                             "v.se",
                             "x.se",
                             "y.se",
                             "gap_flag",
                             "geometry")]
                     } else {
                       out[, c("id",
                               "date",
                               "u",
                               "v",
                               "u.se",
                               "v.se",
                               "x.se",
                               "y.se",
                               "geometry")]
                     } 
                   }
                 }, jmp = , mp = {
                   if ("gap_flag" %in% names(out)) {
                   out <- out[, c("id", "date", "x.se", "y.se", g_columns(out), "gap_flag", "geometry")]
                   } else {
                     out <- out[, c("id", "date", "x.se", "y.se", g_columns(out), "geometry")]
                   }
                   if(normalise & !group) {
                     out <- out |> 
                       group_by(id) |>
                       mutate(g = (g - min(g, na.rm = TRUE))/(max(g, na.rm = TRUE) - min(g, na.rm = TRUE))) |>
                       ungroup()
                     } else if(normalise & group) {
                     out <- out |> 
                       mutate(g = (g - min(g, na.rm = TRUE))/(max(g, na.rm = TRUE) - min(g, na.rm = TRUE)))
                   }
                   out
                 })
               
             } else if (what == "rerouted") {
               if("g" %in% names(out)) {
                 if ("gap_flag" %in% names(out)) {
                 out <- out[, c("id", "date", "x.se", "y.se", g_columns(out), "gap_flag", "geometry")]
                 } else {
                   out <- out[, c("id", "date", "x.se", "y.se", g_columns(out), "geometry")]
                 }
                 if(normalise & !group) {
                   out <- out |> 
                     group_by(id) |>
                     mutate(g = (g - min(g, na.rm = TRUE))/(max(g, na.rm = TRUE) - min(g, na.rm = TRUE))) |>
                     ungroup()
                 } else if(normalise & group) {
                   out <- out |> 
                     mutate(g = (g - min(g, na.rm = TRUE))/(max(g, na.rm = TRUE) - min(g, na.rm = TRUE)))
                 }
               } else {
                 if ("gap_flag" %in% names(out)) {
                  out <- out[, c("id", "date", "x.se", "y.se", "gap_flag", "geometry")]
                 } else {
                   out <- out[, c("id", "date", "x.se", "y.se", "geometry")]
                 }
               }
             } else if (what == "data") {
               out <- out[, c("id", "date", "lc", "smaj", "smin", "eor", "keep", 
                         "obs.type", "emf.x", "emf.y", "geometry")]
             }
             
            } else if (!as_sf) {
             out <- bind_rows(out_lst)
             if (what %in% c("fitted","predicted")) {
               out <- switch(
                 x$ssm[[1]]$pm,
                 rw = {
                   if("gap_flag" %in% names(out)) {
                     out[, c("id", "date", "lon", "lat", "x", "y", "x.se", "y.se", "gap_flag")]  
                   } else {
                     out[, c("id", "date", "lon", "lat", "x", "y", "x.se", "y.se")]
                   }
                   
                   },
                 jcrw = ,
                 ou = ,
                 crw = {
                   if(all(c("s","s.se") %in% names(out))) {
                     if("gap_flag" %in% names(out)) {
                     out[, c("id", "date", "lon", "lat", "x", "y", "x.se", 
                             "y.se", "u", "v", "u.se", "v.se", "s", "s.se", "gap_flag")]
                     } else {
                       out[, c("id", "date", "lon", "lat", "x", "y", "x.se", 
                               "y.se", "u", "v", "u.se", "v.se", "s", "s.se")]
                     }
                     } else {
                       if("gap_flag" %in% names(out)) {
                          out[, c("id", "date", "lon", "lat", "x", "y", "x.se", 
                               "y.se", "u", "v", "u.se", "v.se", "gap_flag")]
                       } else {
                       out[, c("id", "date", "lon", "lat", "x", "y", 
                             "x.se", "y.se", "u", "v", "u.se", "v.se")]
                       }
                       }
                   },
                 jmp = , mp = {
                   if("gap_flag" %in% names(out)) {
                    out <- out[, c("id", "date", "lon", "lat", "x", "y", 
                            "x.se", "y.se", g_columns(out), "gap_flag")]
                   } else {
                     out <- out[, c("id", "date", "lon", "lat", "x", "y", 
                                    "x.se", "y.se", g_columns(out))]
                   }
                    if(normalise & !group) {
                      out <- out |> 
                        group_by(id) |>
                        mutate(g = (g - min(g, na.rm = TRUE))/(max(g, na.rm = TRUE) - min(g, na.rm = TRUE))) |>
                        ungroup()
                    } else if(normalise & group) {
                      out <- out |> 
                        mutate(g = (g - min(g, na.rm = TRUE))/(max(g, na.rm = TRUE) - min(g, na.rm = TRUE)))
                    }
                    out
                 })
               
               out <- as_tibble(out)
               
             } else if (what == "rerouted") {
               if("g" %in% names(out)) {
                 if("gap_flag" %in% names(out)) {
                  out <- out[, c("id", "date", "lon", "lat", "x", "y", "x.se", "y.se", g_columns(out), "gap_flag")]
                 } else {
                   out <- out[, c("id", "date", "lon", "lat", "x", "y", "x.se", "y.se", g_columns(out))]
                 }
                if(normalise & !group) {
                  out <- out |> 
                    group_by(id) |>
                    mutate(g = (g - min(g, na.rm = TRUE))/(max(g, na.rm = TRUE) - min(g, na.rm = TRUE))) |>
                    ungroup()
                } else if(normalise & group) {
                  out <- out |> 
                    mutate(g = (g - min(g, na.rm = TRUE))/(max(g, na.rm = TRUE) - min(g, na.rm = TRUE)))
                }
               } else {
                 if("gap_flag" %in% names(out)) {
                 out <- out[, c("id", "date", "lon", "lat", "x", "y", "x.se", "y.se", "gap_flag")]
                 } else {
                   out <- out[, c("id", "date", "lon", "lat", "x", "y", "x.se", "y.se")]
                 }
               }
               out <- as_tibble(out)
             } else if (what == "data") {
               out <- out[, c("id", "date", "lc", "lon", "lat", 
                              "smaj", "smin", "eor", "obs.type", "keep", 
                              "x", "y", "emf.x", "emf.y")]
             }
            }
           
           ## back to the units of projected input data supplied in m
           if (units == "input") out <- grab_input_units(out, x)

           if(!inherits(out, "sf")) out <- as_tibble(out)
           else {
             ## coerce from tibble to data.frame so row.names can be set to 1:nrow(out)
             class(out) <- c("sf", "data.frame")
             row.names(out) <- 1:nrow(out)
             class(out) <- c("sf", "tbl_df", "tbl", "data.frame")
           }
         },
         mpm_df = if (!is.data.frame(x)) {
           ## fit_mpm() output from aniMotum 1.3-1 on: a list holding the
           ##  fitted tibble, which includes the track locations
           if (what == "data")
             stop("fit_mpm() output holds no separate data; its locations are in grab(x, \"fitted\")",
                  call. = FALSE)
           out <- x$fitted
           if(normalise & !group) {
             out <- out |> 
               group_by(id) |>
               mutate(g = (g - min(g, na.rm = TRUE))/(max(g, na.rm = TRUE) - min(g, na.rm = TRUE))) |>
               ungroup()
           } else if(normalise & group) {
             out <- out |> 
               mutate(g = (g - min(g, na.rm = TRUE))/(max(g, na.rm = TRUE) - min(g, na.rm = TRUE)))
           }
           out
         } else {
           ## fit_mpm() output before 1.3-1: a tibble of fits
           ## remove optimiser crash results from extraction
           nf <- which(sapply(x$mpm, length) < 8)
           if (length(nf) > 0) {
             ## an mpm fit has one row per individual and an id column; a jmpm
             ## fit is a single joint fit with no id column, so report the
             ## crash without ids
             if ("id" %in% names(x)) {
               warning(sprintf("%d optimiser crash(es) removed from output, ids: %s",
                               length(nf), paste(x$id[nf], collapse = ", ")),
                       call. = FALSE, immediate. = TRUE)
             } else {
               warning("the joint move persistence model (jmpm) fit crashed; no fitted values to return",
                       call. = FALSE, immediate. = TRUE)
             }
             x <- x[-nf,]
           }

           out <- lapply(x$mpm, function(.) {
             x <- switch(what, fitted = .$fitted, data = .$data)
             }) 
           out <- bind_rows(out)
           out <- as_tibble(out)
           if(normalise & !group) {
             out <- out |> 
               group_by(id) |>
               mutate(g = (g - min(g, na.rm = TRUE))/(max(g, na.rm = TRUE) - min(g, na.rm = TRUE))) |>
               ungroup()
           } else if(normalise & group) {
             out <- out |> 
               mutate(g = (g - min(g, na.rm = TRUE))/(max(g, na.rm = TRUE) - min(g, na.rm = TRUE)))
           }
           out
         })
         
  return(out)

}

## move persistence columns of an mp or jmp fit: g and g.se from aniMotum
##  1.3-1 on; logit_g, logit_g.se and g in fits made earlier
g_columns <- function(x) intersect(c("logit_g", "logit_g.se", "g", "g.se"), names(x))

## Output of grab() for an ssm_df, in the projection of the input data when
##  those were projected data supplied in m. fit_ssm() records that projection
##  as input.crs on each fit; the SSMs are fitted in the same projection with
##  its units changed to km, so x, y, the geometry, the location standard
##  errors and the velocities and speeds are all scaled from km to m.
grab_input_units <- function(out, x) {
  crs.in <- x$ssm[[1]]$input.crs
  if (is.null(crs.in) || nrow(out) == 0) return(out)
  if (inherits(out, "sf")) {
    out <- st_transform(out, crs.in)
  }
  if (all(c("x", "y") %in% names(out))) {
    out$x <- out$x * 1000
    out$y <- out$y * 1000
  }
  for (v in intersect(c("x.se", "y.se", "u", "v", "u.se", "v.se", "s", "s.se"), names(out))) {
    out[[v]] <- out[[v]] * 1000
  }
  out
}
