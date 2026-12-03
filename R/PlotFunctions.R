options(ragg.max_dim = 100000)


#' Sanitize a string for use as a filename
#'
#' Replaces any character that isn't alphanumeric, `_`, `.`, or `-` with `_`,
#' and truncates to `max_n` characters.
#'
#' @param x String to sanitize.
#' @param max_n Maximum output length.
#' @return The sanitized filename string.
#' @export

safe_filename = function(x, max_n = 180) {
  x = gsub("[^[:alnum:]_\\.-]+", "_", x)       
  if (nchar(x) > max_n) substr(x, 1, max_n) else x
}


#' Create a directory if it doesn't exist and return its normalized path
#'
#' @param path Directory path to ensure exists.
#' @return The normalized path (forward slashes), created if it didn't already exist.
#' @export

ensure_dir_quiet = function(path) {
  if (!dir.exists(path)) dir.create(path, recursive = TRUE, showWarnings = FALSE)
  normalizePath(path, winslash = "/", mustWork = FALSE)
}


gsave_prepare_df_for_csv = function(df) {
  output_df = as.df(df)
  list_columns = vapply(output_df, is.list, logical(1))

  output_df[list_columns] = lapply(
    output_df[list_columns],
    function(column) {
      vapply(
        column,
        function(value) {
          paste(utils::capture.output(dput(value)), collapse = " ")
        },
        character(1)
      )
    }
  )

  output_df
}


gsave_check_outputs = function(paths) {
  output_sizes = file.size(paths)
  missing_paths = paths[is.na(output_sizes) | output_sizes == 0]

  if (length(missing_paths) > 0) {
    missing_lines = paste0(
      "  - ",
      missing_paths,
      " (",
      nchar(missing_paths),
      " characters)"
    )
    stop(
      paste0(
        "gsave() finished but these expected outputs are missing or empty:
",
        paste(missing_lines, collapse = "
"),
        "
Some Windows graphics devices (e.g. ragg PNG/JPEG, used when Cairo ",
        "is unavailable) fail silently when the output path is 260 characters ",
        "or longer. Shorten the title or dir."
      ),
      call. = FALSE
    )
  }

  invisible(paths)
}


# Drop every legend from a ggplot or patchwork; NULL for any other object.
gsave_drop_legend = function(plot) {
  no_legend = ggplot2::theme(legend.position = "none")

  if (inherits(plot, "patchwork")) {
    return(plot & no_legend)
  }

  if (inherits(plot, "ggplot")) {
    return(plot + no_legend)
  }

  NULL
}


# Drop the title, subtitle and caption from a ggplot or patchwork, including a patchwork's
# plot_annotation() text; NULL for any other object. Axis titles and tags are kept.
gsave_drop_titles = function(plot) {
  no_titles = ggplot2::labs(
    title = NULL,
    subtitle = NULL,
    caption = NULL
  )

  if (inherits(plot, "patchwork")) {
    no_annotation = patchwork::plot_annotation(
      title = NULL,
      subtitle = NULL,
      caption = NULL
    )
    return((plot & no_titles) + no_annotation)
  }

  if (inherits(plot, "ggplot")) {
    return(plot + no_titles)
  }

  NULL
}


# Sum the fixed (non-null) widths or heights of a gtable, in inches.
gsave_fixed_size = function(sizes, axis) {
  fixed = grid::unitType(sizes) != "null"

  if (!any(fixed)) {
    return(0)
  }

  convert = if (axis == "width") grid::convertWidth else grid::convertHeight

  sum(convert(sizes[fixed], "in", valueOnly = TRUE))
}


# Width and height (inches) the removed elements (legend, titles) took up: the drawn plot's
# fixed widths and heights minus those of the reduced plot. Panels sized by null units are
# left out of both, so only the removed elements and their spacing are measured.
gsave_removed_size = function(plot,
                              reduced_plot) {
  to_gtable = function(x) {
    if (inherits(x, "patchwork")) {
      return(patchwork::patchworkGrob(x))
    }
    ggplot2::ggplotGrob(x)
  }

  grDevices::pdf(file = NULL)
  measure_device = grDevices::dev.cur()
  on.exit(grDevices::dev.off(measure_device), add = TRUE)

  full = to_gtable(plot)
  bare = to_gtable(reduced_plot)

  c(
    w = max(0, gsave_fixed_size(full$widths, "width") - gsave_fixed_size(bare$widths, "width")),
    h = max(0, gsave_fixed_size(full$heights, "height") - gsave_fixed_size(bare$heights, "height"))
  )
}


# Save a reduced copy of `plot` (legend and/or titles removed) as a cairo PDF, shrunk by the
# space the removed elements took so fixed-size panels keep their size. Returns the path.
gsave_save_reduced_pdf = function(path,
                                  plot,
                                  reduced_plot,
                                  w_in,
                                  h_in,
                                  units) {

  removed_size = gsave_removed_size(
    plot = plot,
    reduced_plot = reduced_plot
  )

  reduced_w = max(0.5, w_in - removed_size[["w"]])
  reduced_h = max(0.5, h_in - removed_size[["h"]])

  ggsave(
    path,
    plot = reduced_plot,
    width = reduced_w,
    height = reduced_h,
    units = units,
    limitsize = FALSE,
    device = cairo_pdf
  )

  path
}


gsave_raster_device = function(path) {
  if (!isTRUE(capabilities("cairo"))) {
    return(NULL)
  }

  extension = tolower(tools::file_ext(path))
  device_fn = switch(
    extension,
    png = grDevices::png,
    jpg = ,
    jpeg = grDevices::jpeg,
    tif = ,
    tiff = grDevices::tiff,
    bmp = grDevices::bmp,
    NULL
  )

  if (is.null(device_fn)) {
    return(NULL)
  }

  # ggplot2::ggsave fills `res` (dpi) and `units` ("in") for device functions
  # that declare them, and passes width/height in inches plus bg.
  function(filename,
           width,
           height,
           res,
           units,
           bg = "white",
           ...) {
    device_fn(
      filename = filename,
      width = width,
      height = height,
      units = units,
      res = res,
      bg = bg,
      type = "cairo",
      ...
    )
  }
}


#' Save a ggplot with a companion PDF, RDS, source data, and README
#'
#' Saves `plot` to `dir` as `type` (default .jpeg), plus a companion PDF
#' (unless `type` is already .pdf), a second PDF with every legend removed
#' (`plot_nolegend.pdf`), two PDFs without the title, subtitle and caption
#' (`plot_notitle.pdf` with the legend, `plot_notitle_nolegend.pdf` without it;
#' switched off by `notitle_pdfs = FALSE`), the plot object as an RDS, any data
#' frames in `dfs` as CSVs, an optional `plot_bundle_object` as
#' `plot_bundle_object.rds`, and an optional `desc` as a readme.txt — all inside
#' a subfolder named after `title`.
#'
#' @param title Base filename (without extension) and subfolder name.
#' @param plot ggplot object to save. Defaults to `last_plot()` if NULL.
#' @param dir Output directory.
#' @param w,h Width/height to save at.
#' @param s Scale multiplier applied to `w`/`h`.
#' @param folders Unused (reserved).
#' @param additional_info Option to save plot object, dfs, description readme. Default is TRUE
#' @param dfs Named list of data frames to save alongside the plot as CSVs.
#'   List-column cells are serialized as readable `dput()` text before export.
#' @param plot_bundle_object Optional complete plot-output object to save as
#'   `plot_bundle_object.rds` inside the plot subfolder.
#' @param overwrite Whether existing plot output may be overwritten. Defaults to
#'   `TRUE`. When `FALSE`, `gsave()` stops before writing anything if either the
#'   primary plot file or the plot component subfolder already exists.
#' @param dpi Resolution for raster output.
#' @param desc Optional description saved as `readme.txt` alongside the plot.
#' @param type File extension for the primary saved plot (default ".jpeg").
#' @param units Units for `w`/`h`: "px"/"pixels", or anything else treated as inches.
#' @param notitle_pdfs Whether to also write `plot_notitle.pdf` and
#'   `plot_notitle_nolegend.pdf` (PDF only; needs `additional_info = TRUE`).
#'   Defaults to `TRUE`.
#' @details With `additional_info = TRUE` and a ggplot or patchwork `plot`,
#'   `plot_nolegend.pdf` is the same plot with `legend.position = "none"`,
#'   saved narrower (or shorter) by the space the legend took, measured from the
#'   drawn plot, so fixed-size panels keep their size. With `notitle_pdfs = TRUE`
#'   `plot_notitle.pdf` drops the title, subtitle and caption (for a patchwork,
#'   those of every subplot and of `plot_annotation()`; axis titles and tags are
#'   kept), saved shorter by the space they took, and `plot_notitle_nolegend.pdf`
#'   also drops every legend. For any other plot object none of these is written.
#'
#'   After writing, `gsave()` verifies that every file it was asked to
#'   produce exists and is non-empty: the primary plot file, and with
#'   `additional_info = TRUE` the companion `plot.pdf`, `plot_nolegend.pdf`,
#'   `plot_notitle.pdf`, `plot_notitle_nolegend.pdf`, `plotObject.RDS`, each
#'   `plotDF_<name>.csv`, `plot_bundle_object.rds` and `readme.txt` when they
#'   apply. If any is missing it stops with an error listing each missing path
#'   and its character length.
#'
#'   Raster output (.png, .jpeg/.jpg, .tiff/.tif, .bmp) is rendered with the
#'   base `grDevices` device using `type = "cairo"` rather than ggplot2's
#'   default (ragg when installed), because ragg writes nothing and raises no
#'   error on Windows when the output path is 260 characters or longer; Cairo
#'   handles long paths. Output pixel dimensions match the previous default
#'   (`w`/`h` in inches times `dpi`). PDF, SVG and other types are unchanged. If
#'   Cairo is unavailable (`capabilities("cairo")` is `FALSE`), ggplot2's
#'   default device is used and the existence check above reports any
#'   silently-missing file.
#' @return Invisible; called for its side effects (files written to disk).
#' @export


gsave = function(title,
                 plot = NULL,
                 dir, 
                 w,
                 h,
                 s=1,
                 folders = NULL,
                 dfs,
                 dpi = 400,
                 additional_info = TRUE,
                 desc = NULL,
                 type = ".jpeg",
                 units = "inches",
                 plot_bundle_object = NULL,
                 overwrite = TRUE,
                 notitle_pdfs = TRUE){

  if (!is.logical(overwrite) || length(overwrite) != 1 || is.na(overwrite)) {
    stop("overwrite must be TRUE or FALSE.", call. = FALSE)
  }

  if (!is.logical(notitle_pdfs) || length(notitle_pdfs) != 1 || is.na(notitle_pdfs)) {
    stop("notitle_pdfs must be TRUE or FALSE.", call. = FALSE)
  }

  if (!is.null(plot_bundle_object) && !isTRUE(additional_info)) {
    stop(
      "plot_bundle_object requires additional_info = TRUE.",
      call. = FALSE
    )
  }
  
  dir_loc = spath(dir)
  final_path = file.path(dir_loc, paste0(title, type))
  additional_info_path = file.path(dir_loc, safe_filename(title))

  if (!overwrite) {
    existing_outputs = c(
      if (file.exists(final_path)) final_path else character(),
      if (isTRUE(additional_info) && dir.exists(additional_info_path)) {
        additional_info_path
      } else {
        character()
      }
    )

    if (length(existing_outputs) > 0) {
      stop(
        paste0(
          "overwrite = FALSE and existing output was found: ",
          paste(existing_outputs, collapse = "; "),
          ". Nothing was saved."
        ),
        call. = FALSE
      )
    }
  }

  prepared_dfs = NULL
  if (isTRUE(additional_info) && !is.null(dfs)) {
    prepared_dfs = imap(
      dfs,
      function(df, name) {
        tryCatch(
          gsave_prepare_df_for_csv(df),
          error = function(error) {
            stop(
              "Could not prepare dfs[['", name, "']] for CSV export: ",
              conditionMessage(error),
              ". Nothing was saved.",
              call. = FALSE
            )
          }
        )
      }
    )
  }
  
  if (!dir.exists(as.character(dir_loc))) {
    print(paste0("Creating directory ", dir_loc))
    folder.path(dir_loc)
  }
  
  

  cat("Saving file to", final_path)
  if(is.null(plot)){plot = last_plot()}
  
  if (tolower(units) %in% c("px", "pixels")) {
    units_used = "in"
    w_in = w / 100 * s
    h_in = h / 100 * s
  } else {
    units_used = "in"
    w_in = w * s
    h_in = h * s
  }
  
  output_paths = final_path
  raster_device = gsave_raster_device(final_path)

  ggsave(
    filename = final_path,
    plot = plot,
    device = raster_device,
    width = w_in,
    height = h_in,
    units = units_used,
    dpi = dpi,
    limitsize = FALSE
  )
  
  # Save additional components
  if(additional_info){
    additional_info = additional_info_path
    additional_info = ensure_dir_quiet(additional_info)
    
    if(type != ".pdf"){
      pdf_path = file.path(additional_info, "plot.pdf")
      output_paths = c(output_paths, pdf_path)
      ggsave(pdf_path,
             plot = plot, 
             width = w_in, 
             height = h_in, 
             units = units_used, 
             limitsize = F,
             device = cairo_pdf)
    }

    no_legend_plot = gsave_drop_legend(plot)

    reduced_plots = list(plot_nolegend.pdf = no_legend_plot)

    if (isTRUE(notitle_pdfs)) {
      no_title_plot = gsave_drop_titles(plot)
      no_title_no_legend_plot = gsave_drop_legend(no_title_plot)

      reduced_plots = c(
        reduced_plots,
        list(
          plot_notitle.pdf = no_title_plot,
          plot_notitle_nolegend.pdf = no_title_no_legend_plot
        )
      )
    }

    for (reduced_name in names(reduced_plots)) {

      reduced_plot = reduced_plots[[reduced_name]]

      if (is.null(reduced_plot)) {
        next
      }

      reduced_path = gsave_save_reduced_pdf(
        path = file.path(additional_info, reduced_name),
        plot = plot,
        reduced_plot = reduced_plot,
        w_in = w_in,
        h_in = h_in,
        units = units_used
      )

      output_paths = c(output_paths, reduced_path)

    }
    
    cat("\nsaved!")
    
    
    if(!is.null(prepared_dfs)){
      csv_file_names = paste0("plotDF_", names(prepared_dfs), ".csv")
      csv_paths = file.path(additional_info, csv_file_names)
      output_paths = c(output_paths, csv_paths)
      imap(prepared_dfs, function(df, name){
        write.csv(df, file = file.path(additional_info, paste0("plotDF_", name, ".csv")),
                  row.names = F)
      })
    }
    
    rds_path = file.path(additional_info, "plotObject.RDS")
    output_paths = c(output_paths, rds_path)
    saveRDS(plot, file = rds_path)

    if (!is.null(plot_bundle_object)) {
      bundle_path = file.path(additional_info, "plot_bundle_object.rds")
      output_paths = c(output_paths, bundle_path)
      saveRDS(
        plot_bundle_object,
        file = bundle_path
      )
    }

    readme_lines = desc

    if (!is.null(dfs) &&
        (!is.null(desc) || !is.null(plot_bundle_object))) {
      dfs_note = paste0(
        "Associated dfs include:\n\n",
        paste(names(dfs), collapse = "\n")
      )
      readme_lines = c(readme_lines, dfs_note)
    }

    if (!is.null(plot_bundle_object)) {
      readme_lines = c(
        readme_lines,
        "plot_bundle_object was saved as plot_bundle_object.rds."
      )
    }
    
    if (length(readme_lines) > 0) {
      readme_path = file.path(additional_info, paste0("readme.txt"))
      output_paths = c(output_paths, readme_path)
      print("saving your README")
      writeLines(
        paste(readme_lines, collapse = "\n\n"),
        con = readme_path
      )
    }
    
  }

  gsave_check_outputs(output_paths)
  invisible(NULL)
}


#' Name a list of objects by their argument expressions
#'
#' Like `list(...)`, but automatically names each element after the
#' expression passed in (so `df_list(a, b)` is equivalent to
#' `list(a = a, b = b)`). Also accepts a single pre-built named list or an
#' inline `list(...)` call.
#'
#' @param ... Objects to bundle into a named list.
#' @return A named list.
#' @export

df_list = function(...) {
  mc = match.call(expand.dots = FALSE)
  dots = list(...)
  deparse1 = function(x) paste(deparse(x), collapse = "")
  
  supplied_names = names(dots)
  if (is.null(supplied_names)) supplied_names = rep("", length(dots))
  
  # If a single thing was passed
  if (length(dots) == 1) {
    x = dots[[1]]
    
    # Explicit name given (e.g. df_list(df_name = df)) -> use it directly
    if (nzchar(supplied_names[1])) {
      return(setNames(list(x), supplied_names[1]))
    }
    
    # If it is a list() call inline, name from its args
    if (is.list(x) && !is.data.frame(x)) {
      expr = mc$...[[1]]
      if (is.call(expr) && identical(expr[[1]], as.name("list"))) {
        out = x
        nms = vapply(as.list(expr)[-1L], deparse1, character(1))
        names(out) = nms
        return(out)
      }
      # Pre-made unnamed list
      if (is.null(names(x))) stop("Unnamed list passed. Name its elements or pass objects directly.")
      return(x)
    }
    
    # Single non-list or data.frame, no explicit name: wrap and name by symbol
    nm = deparse1(mc$...[[1]])
    return(setNames(list(x), nm))
  }
  
  # Variadic: use supplied names where given, else name by symbol
  nms = vapply(seq_along(dots), function(i) {
    if (nzchar(supplied_names[i])) supplied_names[i] else deparse1(mc$...[[i]])
  }, character(1))
  names(dots) = nms
  dots
}
