

get_routine <- function(routine, M) {
  if (routine == 1) {
    par3dinterp(
      times = (0:3) * 2,
      userMatrix = list(
        M,
        rotate3d(M, pi, 1, 0, 0),
        rotate3d(M, pi, 0, 1, 0),
        M
      )
    )
  } else if (routine == 2) {

    par3dinterp(
      times = (0:3) * 2,
      userMatrix = list(
        M,
        rotate3d(M, -pi/2, 1, 0, 0),
        rotate3d(M, pi, 0, 0, 1),
        M
      )
    )
  } else {
    stop("No such routine: ", routine)
  }
}


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' A few demo animation routines
#'
#' This is just a wrapper around \code{rgl} functions \code{play3d()},
#' \code{spin3d()} and \code{par3dinter()}
#'
#' @param routine default: 1
#' @param duration duration. default 5
#'
#' @import rgl
#' @export
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
animate_scene <- function(routine = 1, duration = 6) {

  M <- par3d('userMatrix')
  on.exit(par3d(userMatrix = M))

  f <- get_routine(routine, M)

  play3d(f, duration = duration)

}


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' A few demo animation routines
#'
#' This is just a wrapper around \code{rgl} functions \code{play3d()},
#' \code{spin3d()} and \code{par3dinter()}
#'
#' @param gif_name name of gif output file
#' @param routine default: 1
#' @param duration duration. default 5
#' @param fps frames per second. default 10
#'
#' @import rgl
#' @export
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
save_animated_scene <- function(gif_name = "ggrgl.gif", routine = 1, duration = 6, fps = 10) {

  M <- par3d('userMatrix')
  on.exit(par3d(userMatrix = M))

  f <- get_routine(routine, M)

  gif_frames <- movie3d(
    f,
    duration = duration,
    verbose  = FALSE
  )

  if (requireNamespace('magick', quietly = TRUE) && requireNamespace('gifski', quietly = TRUE)) {
    magick::image_write_gif(gif_frames, gif_name, delay = 1/fps)
  } else {
    warning("The following packages must be installed to save animations: magick, gifski")
  }

  invisible(gif_frames)
}





if (FALSE) {

  library(rgl)
  plot3d( cube3d(col = "green") )
  animate_scene()

  zz <- save_animated_scene()

  close3d()

}
# Preserve the positional arguments accepted by the previous rgl interfaces.
set_scene_light <- function(theta = 0, phi = 0, viewpoint.rel = TRUE,
                            ambient = "#FFFFFF", diffuse = "#FFFFFF",
                            specular = "#FFFFFF", x = NULL, y = NULL, z = NULL) {
  args <- as.list(match.call())[-1L]
  if (missing(phi) && is.null(x)) {
    args$phi <- 0
  }
  do.call(rgl::light3d, args)
}

set_scene_background <- function(sphere = FALSE, fogtype = "none",
                                 color = c("black", "white"), back = "lines",
                                 fogScale = 1, ...) {
  fogScale <- as.numeric(fogScale)
  stopifnot(length(fogScale) == 1L, fogScale > 0)
  # Older rgl versions honor non-default fog scales in rgl.bg. Use the
  # modern interface when the legacy function has been made defunct.
  if (fogScale != 1 && "rgl.bg" %in% getNamespaceExports("rgl")) {
    legacy_bg <- getExportedValue("rgl", "rgl.bg")
    used_legacy <- tryCatch(
      withCallingHandlers({
        legacy_bg(sphere = sphere, fogtype = fogtype, color = color,
                  back = back, fogScale = fogScale, ...)
        TRUE
      }, deprecatedWarning = function(w) invokeRestart("muffleWarning")),
      defunctError = function(e) FALSE
    )
    if (used_legacy) {
      return(invisible(NULL))
    }
  }

  rgl::material3d(color = color, back = back, ...)
  rgl::bg3d(color = color, sphere = sphere, back = back, fogtype = fogtype,
            fogScale = fogScale, lit = rgl::material3d("lit"))
}
