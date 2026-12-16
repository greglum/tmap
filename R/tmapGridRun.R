tmapGridRun = function(o, q, show, knit, knit_opts, args) {
	gts = get("gts", .TMAP_GRID)

	if (show) {
		if (o$show_gif_ani) {
			d = tempfile("tmap_plots")
			if (!dir.create(d)) stop("Could not create a directory for animation frames.")
			on.exit(unlink(d, recursive = TRUE))
			devsize = c(grid::convertWidth(grid::unit(1, "npc"), unitTo = "inch", valueOnly = TRUE) * 72 * o$dpr,
						grid::convertHeight(grid::unit(1, "npc"), unitTo = "inch", valueOnly = TRUE) * 72 * o$dpr)
		}

		mapply(function(gt,i) {
			if (o$show_gif_ani) {
				png(paste0(d, "/plot", sprintf("%03d", i), ".png"), width = devsize[1], height = devsize[2], res = 72*o$dpr, type = "cairo-png")
				tryCatch({
					grid::grid.newpage()
					tmapGridDraw(gt)
				}, finally = dev.off())
			} else {
				if (is.null(o$vp) && i != 1L) grid::grid.newpage()
				tmapGridDraw(gt)
			}
		}, gts, seq_along(gts), SIMPLIFY = FALSE)
	}
	if (!is.null(o$vp)) upViewport(1)
	if (length(gts) == 1) gts = gts[[1]]

	if (show && o$show_gif_ani) {
		files = animation_frame_files(d)
		if (o$play == "pingpong") files = c(files, rev(files))
		filename = tempfile(fileext = ".gif")
		create_animation(filename = filename, files = files, width = devsize[1], height = devsize[2], delay = NA, fps = o$fps, loop = o$play != "once", progress = FALSE, gif = TRUE, showAni = TRUE, dpr = o$dpr, knit = knit, knit_opts = knit_opts)
		if (knit && !knitr::is_latex_output()) {
			knitr_path <- knitr::fig_path('.gif', knit_opts)
			dir.create(dirname(knitr_path), showWarnings = FALSE, recursive = TRUE)
			file.copy(filename, knitr_path, overwrite = TRUE)
			if (is.null(knit_opts$out.width)) {
				knit_opts$out.width <- knit_opts$fig.width * knit_opts$dpi / (knit_opts$fig.retina %||% 1)
			}
			return(do.call(knitr::knit_print, c(list(x = knitr::include_graphics(knitr_path), options = knit_opts), args)))
		}
	}

	gts
}

tmapGridStream = function(pages, facet_pages, plot_panels, plot_components) {
	on.exit({
		.TMAP_GRID$gts = NULL
	})
	facets_by_page = split(seq_along(facet_pages), factor(facet_pages, levels = pages))
	for (k in pages) {
		plot_panels(k, facets_by_page[[k]])
		plot_components(k)
		tmapGridDraw(.TMAP_GRID$gts[[k]])
		.TMAP_GRID$gts[k] = list(NULL)
		if (k < length(pages)) grid::grid.newpage()
	}
}

tmapGridDraw = function(gt) {
	withCallingHandlers(
		tryCatch({
			grid::grid.draw(gt)
		}, error = function(e) {
			msg = conditionMessage(e)
			stop(msg, "\nIf this is a spatial data issue, try adding + tm_check_fix()", call. = FALSE)
		}),
		warning = function(w) {
			if (grepl("Unknown group", conditionMessage(w))) {
				warning("Layer blending (blend) is not supported by the current graphics device on this run. Try re-plotting.", call. = FALSE)
				invokeRestart("muffleWarning")
			}
		}
	)
}
