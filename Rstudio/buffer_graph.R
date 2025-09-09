# Buffer and intersect for  sample
buf_one   <- buffers[i, ]
wbody_one <- waterbodies_sf[has_wbody[[i]], ]

pad_m <- radius_km * 500
bb    <- st_bbox(st_buffer(buf_one, dist = pad_m))

ggplot() +
  geom_sf(data = buf_one, fill = NA, color = "red", linetype = "dashed", linewidth = 0.9) +
  geom_sf(data = wbody_one, color = "steelblue", alpha = 0.9, size = 1.1) +
  geom_sf(data = species_sf[i, ], color = "red", size = 1.5) +
  coord_sf(xlim = c(bb["xmin"], bb["xmax"]),
           ylim = c(bb["ymin"], bb["ymax"]),
           expand = FALSE) +
  labs(
    title    = paste0("Sample #", i, " — ", radius_km, " km radius"),
    subtitle = "Dashed red circle = radius; blue = waterbodies inside",
    x = NULL, y = NULL
  ) +
  theme_minimal(base_size = 12)

