##' @title Fit Continuous-Time State-Space Models to filter Argos satellite 
##' geolocation data
##'
##' @description fits: i) a simple random walk (`rw`) ii) a correlated random walk
##' (`crw` - a random walk on velocity), or iii) a time-varying move persistence 
##' model (`mp`), all in continuous-time, to filter Argos LS, and/or KF/KS 
##' location data, GPS data, and/or generic locations with associated standard 
##' errors (e.g., processed light-level geolocation data, or high-resolution 
##' acoustic telemetry data). Location data of different types can combined in a 
##' single data frame (see details). Predicts locations at user-specified time 
##' intervals (regular or irregular).
##'
##' @param x a `data.frame`, `tibble` or `sf-tibble` of observations, depending 
##' on the tracking data type. See more in the Details section, below, and the 
##' Overview vignette \code{vignette("Overview", package = "aniMotum")}.
##' @param vmax max travel rate (m/s) to identify implausible locations
##' @param ang angles (deg) of implausible location "spikes" 
##' @param distlim lengths (m) of implausible location "spikes" 
##' @param spdf (logical) turn pre-filtering on (default; TRUE) or off
##' @param min.dt minimum allowable time difference between observations;
##' `dt <= min.dt` will be ignored by the SSM. Default is 0: all time
##' differences > 0 are allowed.
##' @param pf just pre-filter the data, do not fit the SSM (default is FALSE)
##' @param model fit a simple random walk (`rw`), correlated random walk
##' (`crw`), a time-varying move persistence model (`mp`), or a joint
##' (hierarchical) move persistence model fitted to all individuals at once
##' (`jmp`), or a joint correlated random walk (`jcrw`), all as
##' continuous-time process models. `ou` is the continuous-time correlated
##' random walk of Johnson et al. (2008, Ecology 89: 1208-1215): velocity is an
##' Ornstein-Uhlenbeck process with decay rate `beta` (per hour), so velocity
##' autocorrelation over a time interval dt is exp(-beta dt). `crw` is its
##' limit as `beta` goes to 0. `jcrw` parameterises the velocity
##' innovation covariance by its magnitude, anisotropy and orientation rather
##' than by `D_x`, `D_y` and `rho_p`, so that the quantities shared among
##' individuals do not depend on which way each animal travelled. The `jmp`
##' model shares
##' parameters among individuals according to `share`; in particular it pools
##' `sigma_g`, which is what makes the estimated move persistence `g_t`
##' comparable between individuals. See [aniMotum::share_control]
##' @param time.step options: 1) the regular time interval, in hours, to predict to; 
##' 2) a vector of prediction times, possibly not regular, must be
##' specified as a data.frame with id and POSIXt dates; 3) NA - turns off 
##' prediction and locations are only estimated at observation times. 
##' @param emf optionally supplied data.frame of error multiplication factors for 
##' Argos location quality classes. Default behaviour is to use the factors 
##' supplied by [aniMotum::emf]
##' @param map a named list of parameters as factors that are to be fixed during
##' estimation, e.g., `list(psi = factor(NA))`
##' @param parameters a list of initial values for all model parameters and
##' unobserved states, default is to let sfilter specify these. Only play with
##' this if you know what you are doing
##' @param fit.to.subset fit the SSM to the data subset determined by 
##' [aniMotum::prefilter] (default is TRUE)
##' @param control list of control settings for the outer optimizer 
##' (see [aniMotum::ssm_control] for details)
##' @param inner.control list of control settings for the inner optimizer 
##' (see [TMB::MakeADFun] for additional details)
##' @param projection how to project longitude and latitude to the x,y
##' coordinates the models are fitted in. `"mercator"` (default) uses the
##' global Mercator grid, as previous versions did. `"auto"` chooses a
##' projection from the geographic extent of the data using
##' [aniMotum::auto_crs], which matters when tracks span a wide band of
##' latitude - see `vignette("Projections", package = "aniMotum")`. A proj4
##' string may also be supplied directly.
##'
##' This argument applies ONLY when `x` is not an `sf` object. Any `sf` object
##' is respected exactly as supplied, longlat or projected, so data prepared
##' upstream reach the model in the projection they were prepared in and are
##' never put through a second projection. `projection` is ignored, with a
##' message, if `x` is an `sf` object
##' @param share for `model = "jmp"` only, a parameter sharing specification
##' from [aniMotum::share_control] controlling which parameters are pooled
##' across individuals, which are hierarchical, and which are estimated
##' separately for each individual. Ignored by the other models
##' @param init for `model = "jmp"` only, how to initialise the joint fit.
##' `"individual"` (default) first fits each track separately with the `crw`
##' model and uses those estimates as starting values; `"moment"` uses
##' moment-based starting values. Per-individual initialisation costs an extra
##' pass over the data but substantially improves convergence
##' @param haulout optional. Either a path to an SMRU haulout CSV file or a
##' pre-read data frame with columns `s_date` and `e_date` defining haulout
##' intervals. When supplied, [aniMotum::smru_haulout] is called internally to
##' stamp an `ho` indicator onto `x` before model fitting. Only applies to SMRU
##' tag data. Default `NULL` (no haulout information used).
##' @param ho.ref name of the individual ID column in the haulout file that
##' corresponds to `id` in `x`. Passed to [aniMotum::smru_haulout] as the
##' `ref` argument. Default `"ref"`.
##' @param ho.id_fun optional function to transform individual IDs in the
##' haulout file before matching against `x$id`. Passed to
##' [aniMotum::smru_haulout] as the `id_fun` argument. Default `NULL`.
##' @param ... variable name arguments passed to format_data, see 
##' [aniMotum::format_data] for details 
##'
##' @details `x` is a `data.frame`, `tibble`, or `sf-tibble` with 5, 7 or 8 
##' columns (the default format), depending on the tracking data type. Argos 
##' Least-Squares and GPS data should have 5 columns in the following order: 
##' **`id`, `date`, `lc`, `lon`, `lat`**. Where `date` can be a POSIX object or text
##' string in YYYY-MM-DD HH:MM:SS format. If a text string is supplied then the
##' time zone is assumed to be `UTC`. lc (location class) can include the 
##' following values: 3, 2, 1, 0, A, B, Z, G, or GL. The latter two are for GPS 
##' locations and 'Generic Locations', respectively. Class Z values are assumed 
##' to have the same error variances as class B. By default, class `G` (GPS) 
##' locations are assumed to have error variances 10x smaller than Argos class 3 
##' variances, but unlike Argos error variances the GPS variances are the same for 
##' longitude and latitude. 
##' 
##' The [aniMotum::format_data] function can be used as a data pre-processing 
##' step or called automatically within `fit_ssm` to restructure data that is 
##' not in one of the above default formats. The minimum essential variables: 
##' **`id`, `date`, `lc`, `lon`, `lat`** must exist in the input data but they can
##' have different names and exist in a different column order. See 
##' [aniMotum::format_data] for details.
##' 
##' See [emf] for details on how to modify these assumptions. 
##' 
##' Argos Kalman Filter (or Kalman Smoother) data should have 8 columns, 
##' including the above 5 plus **`smaj`, `smin`, `eor`** that contain Argos error 
##' ellipse variables (in m for `smaj`, `smin` and deg for `eor`). 
##' 
##' Generic locations can be modelled provided each longitude and latitude 
##' (or X and Y) coordinate has a corresponding standard error. These data should 
##' have 7 columns, including the above 5 plus two extra columns, typically
##' named `x.sd`, `y.sd` that provide the standard errors for the longitude, 
##' latitude (or X, Y) coordinates. Longitude and latitude standard errors should
##' be in degrees, whereas X and Y standard errors should be in m. In either case, 
##' all `lc` values should be set to `GL` (Generic Location), the helper function
##' [format_data] will add the `lc` variable to the input data automatically. 
##' 
##' Multiple location data types can be combined in a single data frame 
##' (see the Overview vignette for examples). 
##' 
##' When data are provided as an `sf-tibble`, the user-specified projection is 
##' respected, although projected units are always transformed to km to improve 
##' SSM convergence efficiency. Projected data supplied in m are returned in m
##' by [grab] (see its `units` argument). Otherwise, longlat data are re-projected 
##' internally to a global Mercator grid and provided as the default output. 
##' A simple `tibble`, without a geom, of `lon,lat` and `x,y` location estimates
##'  can be obtained by using [grab] with the argument `as_sf = FALSE`.
##' 
##' @return a list with components
##' * `call` the matched call
##' * `predicted` an sf tbl of predicted location states
##' * `fitted` an sf tbl of fitted locations
##' * `par` model parameter summary
##' * `data` an augmented sf tbl of the formatted input data
##' * `inits` a list of initial values
##' * `pm` the process model fit, either "rw" or "crw"
##' * `ts` time time.step in h used
##' * `opt` the object returned by the optimizer
##' * `tmb` the TMB object
##' * `rep` TMB sdreport
##' * `aic` the calculated Akaike Information Criterion
##' * `time` the processing time for sfilter
##'
##' @references
##' Jonsen ID, Patterson TA, Costa DP, et al. (2020) A continuous-time state-space
##'  model for rapid quality-control of Argos locations from animal-borne tags. 
##'  Movement Ecology 8:31 
##' 
##' Jonsen ID, McMahon CR, Patterson TA, et al. (2019) Movement responses to 
##' environment: fast inference of variation among southern elephant seals with 
##' a mixed effects model. Ecology. 100(1):e02566 
##' 
##' @examples
##' ## fit crw model to Argos LS data
##' fit <- fit_ssm(ellie, vmax = 4, model = "crw", time.step = 24, 
##' control = ssm_control(verbose = 0)) 
##' 
##' ## time series plots of fitted values and observations
##' plot(fit, what = "fitted", type = 1, ask = FALSE)
##'
##' ## 2-D tracks plots of predicted values and observations
##' plot(fit, what = "predicted", type = 2, ask = FALSE)
##'
##'
##' @export
##' @md

fit_ssm <- function(x,
                    vmax = 5,
                    ang = c(15,25),
                    distlim = c(2500,5000),
                    spdf = TRUE,
                    min.dt = 0,
                    pf = FALSE,
                    model = "crw",
                    time.step = NA,
                    emf = NULL,
                    map = NULL,
                    parameters = NULL,
                    fit.to.subset = TRUE,
                    control = ssm_control(),
                    inner.control = NULL,
                    share = share_control(),
                    init = c("individual", "moment"),
                    projection = "mercator",
                    haulout   = NULL,    # NEW
                    ho.ref    = "ref",   # NEW
                    ho.id_fun = NULL,    # NEW
                    ...
                    )
{

  dots <- list(...)
  
  stopifnot("model can only be 1 of `rw`, `crw`, `ou`, `mp`, `jmp`, or `jcrw`" = model %in% c("rw","crw","ou","mp","jmp","jcrw"))
  init <- match.arg(init)
  
## check args - most args handled by prefilter() & sfilter()
  if(!is.data.frame(x))  
    stop("x must be a data.frame, tibble or sf-tibble, see `?fit_ssm for details`")
  if(!is.logical(pf)) 
    stop("pf must be either FALSE (fit model) or TRUE (only run prefilter)")
  
## warnings for deprecated arguments
  if(all("verbose" %in% names(dots), !is.null(dots$verbose))) {
    warning("the `verbose` arg is deprecated & will be removed in the next version, use `control = ssm_control(verbose)` instead. See `?ssm_control for details",
            call. = FALSE, immediate. = TRUE, noBreaks. = TRUE)
    control$verbose <- dots$verbose
  }
  if(all("optim" %in% names(dots), !is.null(dots$optim))) {
    warning("the `optim` arg is deprecated & will be removed in the next version, use `control = ssm_control(optim)` instead. See `?ssm_control for details",
            call. = FALSE, immediate. = TRUE, noBreaks. = TRUE)
    if(dots$optim %in% c("nlminb", "optim")) control$optim <- dots$optim
    else stop("invalid optimiser specified, see ?ssm_control for options")
  }
  if(all("optMeth" %in% names(dots), !is.null(dots$optMeth))) {
    warning("the `optMeth` arg is deprecated & will be removed in the next version, use `control = ssm_control(method)` instead. See `?ssm_control for details",
            call. = FALSE, immediate. = TRUE, noBreaks. = TRUE)
    if(dots$optMeth %in% c("L-BFGS-B", "BFGS", "Nelder-Mead", "CG", "SANN", "Brent"))
      control$method <- dots$optMeth
    else stop("invalid optimisation method specified, see ?ssm_control for options")
  }
  if(all("lpsi" %in% names(dots), !is.null(dots$lpsi))) {
    warning("the `lpsi` arg is deprecated & will be removed in the next version, use `control = ssm_control(lower)` instead. See `?ssm_control for details",
            call. = FALSE, immediate. = TRUE, noBreaks. = TRUE)
    control$lower <- list(l_psi = dots$lpsi)
  }

  if (!is.null(haulout)) {
    x <- smru_haulout(
      x       = x,
      haulout = haulout,
      ref     = ho.ref,
      id_fun  = ho.id_fun
    )
  }
  
  ## Extract ho lookup BEFORE format_data() or prefilter() touch the data.
  ## Store as a plain data.frame keyed on id + date so it can be joined back
  ## inside sfilter()/mpfilter() onto d.all after the prediction grid is built.
  if ("ho" %in% names(x)) {
    ho_lookup <- as.data.frame(x)[, c("id", "date", "ho")]
    ho_lookup$date <- as.POSIXct(ho_lookup$date, tz = "UTC")
  } else {
    ho_lookup <- NULL
  }
  
  ## Extract the measurement-parameter grouping variable, if one was named in
  ## share_control(). Like ho, it must be taken BEFORE format_data() and
  ## prefilter() drop unknown columns. One row per individual.
  if (!is.null(share$group)) {
    if (!share$group %in% names(x))
      stop("share_control(group = \"", share$group, "\") was specified but `",
           share$group, "` is not a variable in x", call. = FALSE)
    group_lookup <- unique(as.data.frame(x)[, c("id", share$group)])
    if (anyDuplicated(group_lookup$id))
      stop("the grouping variable `", share$group, "` must take a single value ",
           "per individual", call. = FALSE)
  } else {
    group_lookup <- NULL
  }
  
  ## ensure data is in expected format
  if(!inherits(x, "fG_format")) x <- format_data(x, ...) 

  ## The SSMs are fitted in km. Projected data supplied in m - an sf object
  ## with a projected crs in m, or x,y coordinates, which are taken to be
  ## Mercator in m - are recorded with their crs, so grab() can return the
  ## estimates in that crs, in m.
  input.crs <- input_crs_m(x)
  
  ## -- projection -------------------------------------------------------------
  ## aniMotum chooses a projection for itself ONLY when the data arrive
  ## unprojected, that is, not as an sf object. Any sf object is respected
  ## exactly as supplied, so data prepared upstream (by ArgosQC, for instance)
  ## reach the model in the projection they were prepared in and are never put
  ## through a second projection.
  ##
  ## The choice is made once, from all individuals together, never per
  ## individual. Projecting each animal separately would leave their parameter
  ## estimates in different, differently distorted frames, so they could not be
  ## compared across a deployment - and for `jmp` it would make pooling
  ## meaningless.
  prj <- NULL

  if (inherits(x, "sf")) {
    if (!identical(projection, "mercator"))
      message("`projection` ignored: x is an sf object, so its own projection ",
              "is used")

  } else if (!identical(projection, "mercator")) {
    if (!"lon" %in% names(x)) {
      warning("`projection` ignored: x does not carry lon,lat coordinates",
              call. = FALSE)

    } else if (identical(projection, "auto")) {
      prj <- auto_crs(x$lon, x$lat)
      if (control$verbose >= 1)
        cat(paste0("projecting to: ", prj, "\n"))

    } else if (is.character(projection) && length(projection) == 1) {
      prj <- projection

    } else {
      stop("`projection` must be \"mercator\", \"auto\", or a single proj4 ",
           "string", call. = FALSE)
    }
  }

  ## apply prefilter
  fit <- lapply(split(x, x$id),
                function(xx) {
                  prefilter(x = xx,
                            vmax = vmax,
                            ang = ang,
                            distlim = distlim,
                            spdf = spdf,
                            min.dt = min.dt,
                            emf = emf,
                            prj = prj)
                })
  
  ## if pf = TRUE then just prefilter & return result
  if(pf){
    fit <- try(do.call(rbind, fit))
    
    ## this shouldn't happen as invalid data should error at format_data() step
    if(inherits(fit, "try-error")) 
    stop("something went wrong trying to put prefilter-ed tracks back together")
    
  } else {
    if(control$verbose == 1)
      cat(paste0("fitting ", model, " SSM to ", length(fit), " tracks...\n"))
    if(model %in% c("crw", "rw", "ou")) {
      fit <- lapply(fit,
                    function(x) {
                      sfilter(
                        x = x,
                        model = model,
                        time.step = time.step,
                        parameters = parameters,
                        map = map,
                        fit.to.subset = fit.to.subset,
                        control = control,
                        inner.control = inner.control,
                        ho_lookup = ho_lookup
                      )
                    })
      
    } else if (model %in% c("jmp", "jcrw")) {
      ## the joint model is fitted to all individuals at once, so the
      ## prefiltered list is passed through rather than looped over
      fit <- jsfilter(
        x = fit,
        model = model,
        time.step = time.step,
        share = share,
        parameters = parameters,
        map = map,
        fit.to.subset = fit.to.subset,
        control = control,
        inner.control = inner.control,
        ho_lookup = ho_lookup,
        group_lookup = group_lookup,
        init = init
      )
      
    } else if (model == "mp") {
      fit <- lapply(fit,
                    function(x) {
                      mpfilter(
                        x = x,
                        model = model,
                        time.step = time.step,
                        parameters = parameters,
                        map = map,
                        fit.to.subset = fit.to.subset,
                        control = control,
                        inner.control = inner.control,
                        ho_lookup = ho_lookup
                      )
                    })
      
    }
    
    fit <- lapply(fit, function(f) { f$input.crs <- input.crs; f })
    fit <- tibble(id = names(fit), ssm = fit)

    ## Kinéis tracks whose standard errors were not inflated (mixed observation
    ##  types, or no default factor for the model); see ssm_control()
    ki.notes <- vapply(fit$ssm, function(x)
      if (is.null(x$se.inflation)) NA_character_ else x$se.inflation$note, character(1))
    not.inflated <- !is.na(ki.notes) & grepl("not inflated", ki.notes)
    if (any(not.inflated)) {
      message("Kineis standard errors not inflated for ", sum(not.inflated), " track(s): ",
              paste(unique(ki.notes[not.inflated]), collapse = "; "),
              ". See ?ssm_control (kineis$se.inflation).")
    }
    ## Did this fit come back complete? sfilter(), mpfilter() and jsfilter()
    ## return the full object on success and a short one carrying `errmsg` when
    ## the optimiser fails. This used to be tested as `length(x) == 15`, which
    ## silently made the number of elements in that list part of the package's
    ## interface: adding a single field to a fit object turned every fit into a
    ## failure, and `sapply` then returned a list of NULLs rather than a logical
    ## vector, so the failure surfaced far away as "'list' object cannot be
    ## coerced to type 'logical'". Test for what is actually needed instead.
    ok <- vapply(fit$ssm,
                 function(x) !is.null(x$opt) && !is.null(x$rep),
                 logical(1))

    fit <- tibble(fit,
                  converged = vapply(seq_along(fit$ssm), function(i)
                    isTRUE(ok[i] &&
                             fit$ssm[[i]]$opt$convergence == 0), logical(1)),
                  pdHess = ok,
                  pmodel = sapply(fit$ssm, function(x) x$pm)
    )

  }

  ## A joint fit is one model fitted to all the tracks at once, not one model
  ## per track. The tibble keeps a row per individual because the states really
  ## are per individual, but the fit-level quantities - objective, convergence,
  ## AICc - belong to the whole thing. jssm_df exists so that summary() and
  ## print() can say so; it inherits from ssm_df, so grab(), plot() and map()
  ## dispatch exactly as before.
  class(fit) <- append("ssm_df", class(fit))

  ## jssm_df ahead of ssm_df so summary() and print() dispatch to the joint
  ## methods, while everything else inherits the ssm_df behaviour
  if (!pf && model %in% c("jmp", "jcrw"))
    class(fit) <- append("jssm_df", class(fit))

  return(fit)
}

## crs of projected input data in m, or NULL: an sf object with a projected
##  crs in m, or (not sf) x,y coordinates, which pf_sf_project() takes to be
##  Mercator in m
input_crs_m <- function(x) {
  if (inherits(x, "sf")) {
    crs <- sf::st_crs(x)
    if (is.na(crs) || isTRUE(sf::st_is_longlat(x))) return(NULL)
    u <- crs$units_gdal
    p4 <- crs$proj4string
    m <- isTRUE(u %in% c("metre", "meter", "Meter", "m")) ||
      isTRUE(grepl("+units=m( |$)", p4))
    if (m) crs else NULL
  } else if (!"lon" %in% names(x) && all(c("x", "y") %in% names(x))) {
    sf::st_crs("+proj=merc +units=m +datum=WGS84 +no_defs")
  } else {
    NULL
  }
}
