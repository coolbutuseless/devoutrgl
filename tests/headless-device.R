library(devoutrgl)

rgl::open3d(useNULL = TRUE)
previous <- rgl::cur3d()
rgldev(
  show_window = FALSE,
  close_window = TRUE,
  light = list(0, 0, FALSE, diffuse = "green"),
  background = list(TRUE, "linear", "wheat")
)
graphics::plot(c(1, 2), c(1, 2), type = "l", axes = FALSE, ann = FALSE)

scene <- rgl::scene3d()$objects
light <- Filter(function(object) object$type == "light", scene)[[1]]
background <- tail(Filter(function(object) object$type == "background", scene), 1)[[1]]
stopifnot(
  any(rgl::ids3d()$type %in% c("lines", "linestrip")),
  identical(light$viewpoint, FALSE),
  isTRUE(all.equal(unname(light$colors[2, 1:3]), c(0, 1, 0))),
  identical(background$sphere, TRUE),
  identical(background$fogtype, "linear"),
  isTRUE(all.equal(unname(background$colors[1, 1:3]), as.numeric(grDevices::col2rgb("wheat")) / 255))
)

grDevices::dev.off()
stopifnot(rgl::cur3d() == previous)
rgl::close3d()
