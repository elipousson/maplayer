library(ggplot2)

ggplot() +
  layer_mapbox(
    # data = priority_areas,
    # diag_ratio = 0.15,
    data = mapbaltimore::baltimore_city,
    diag_ratio = 0.025,
    style_url = "mapbox://styles/mapbox/light-v10",
    attribution = FALSE,
    scaling_factor = "2x",
    # style_url = "mapbox://styles/mapbox/streets-v8",
    expand = FALSE
  ) +
  theme(
    plot.background = element_rect(color = "black")
  )
