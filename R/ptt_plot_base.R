#' @importFrom plotly layout
ptt_plot_set_grid <- function(p, grid_color) {
  p |> layout(
    #xaxis = list(showgrid = TRUE, gridcolor = grid_color, size =1.5),
    xaxis = list(showgrid = TRUE, gridcolor = "#FFFFFF", size =1.5),
    yaxis = list(showgrid = TRUE, gridcolor = grid_color, size = 1.5)
  )
}

#' @importFrom plotly layout config
ptt_plot_set_defaults <- function(p, range = list(x = c(NA,NA), y = c(NA,NA))) {
  if(!"x" %in% names(range)) { range$x <- c(NA,NA) }
  if(!"y" %in% names(range)) { range$y <- c(NA,NA) }
  if(!all(is.na(range$y)) & any(is.na(range$y)) || !all(is.na(range$x)) & any(is.na(range$x))) {
    message("Provide both ends for any axis limits!")
  }
  config(p, locale = "fi") |>
    layout(separators = ", ") |>
    layout(xaxis = if(all(is.na(range$x))) { list(fixedrange = T) } else { list(fixedrange = T, range = range$x) },
           yaxis = list(fixedrange = T, range = range$y)) |>
    layout(hovermode = "compare") |>
    ptt_plot_set_axis_labels()

}

#' @importFrom stringr str_c str_extract_all str_replace_all str_squish str_wrap
#' @importFrom htmlwidgets JS
#' @importFrom plotly config
#' @importFrom purrr pmap
#' @importFrom tidyr drop_na
#' @importFrom fontawesome fa
ptt_plot_set_modebar <- function(p, title, subtitle, png_layout, reset = F) {

  if (reset == T) { p <- config(p, modeBarButtons = NULL) }

  if(is.na(title)) {
    dl_title <- "img"
  } else {
    dl_title <- str_extract_all(title, "[a-zåäö,A-ZÅÄÖ,\\s,_,\\.,0-9]", simplify = T) |>
      str_c(collapse = "") |>
      str_squish() |>
      tolower() |>
      str_replace_all(c("ä" = "a", "å" = "o", "ö" = "o", " |\\." = "_"))
  }

  js_string <- function(wd, ht, suffix, layout, ttl = dl_title) {
    split_title <- list(
      str_c("\\<span>\\<b>",p$title,"\\</b><span style='font-size: 75%'><br>",p$subtitle,"\\</span>\\</span>"),
      str_c("\\<span>\\<b>",str_replace(str_wrap(p$title, round((p$title %>% str_length())/2))%>% str_replace_all(c("\n" = " ")),"\n","\\<br>"),"\\</b>\\<span style='font-size: 75%'>\\<br>",p$subtitle,"\\</span>\\</span>"))
    str_c('
          function(gd) {
          let oldlayout = JSON.parse(JSON.stringify(gd.layout))
          delete gd.layout.xaxis.rangeslider;
          delete gd.layout.height
          Plotly.relayout(gd, {height: ',ht,', width: ',wd,',
          "annotations[0].y": ',layout$font_sizing$caption,',
          "annotations[1].y": ',layout$font_sizing$caption,',
          "annotations[2].y": ',layout$font_sizing$caption,',
          "xaxis.tickfont.size": ',layout$font_sizing$main,',
          "yaxis.tickfont.size": ',layout$font_sizing$main,',
          "title.font.size": ',layout$font_sizing$title,'})
          setVerticalLayout({"width": true}, gd, ',layout$font_sizing$main,', ["',split_title[[1]],'","',split_title[[2]],'"])
          Plotly.downloadImage(gd, {format: "png", width: ',wd,', height: ',ht,', filename: "',ttl,'_',suffix,'"});
          Plotly.relayout(gd, oldlayout)
          delete oldlayout
          }
   ')
  }

  mark_file <- system.file("image", "TosiData-mark.svg", package = "pttrobo", mustWork = TRUE)
  tosidata_btn <- list(
    name = "Powered by TosiData",
    icon = list(name = "TosiData", svg = paste(readLines(mark_file), collapse = "")),
    click = JS("function() { window.open('https://tosidata.com/', '_blank', 'noopener'); }")
  )

  dl_icon <- function(fa_icon, scale = 0.032, translate = c(0,0)) {
    transform_string <- str_c("translate(",translate[1],",",translate[2],") scale(",scale,")")
    list(path = fa(name = fa_icon) |> as.character() |> str_extract("(?<=d\\=\")[^\"]{1,}") |> str_replace_all(" ",","),
         transform = transform_string)
  }

  dl_conference_btn <- list(
    name = "Lataa kuva (leveä)",
    icon = dl_icon("image"),
    click = JS(js_string(1280,720,"levea",png_layout$lg))
  )

  dl_btn <- list(
    name = "Lataa kuva (kapea)",
    icon = dl_icon("file-image", 0.025, c(2.7,2)),
    click = JS(js_string(810,720,"kapea",png_layout$lg)))

  dl_twitter_btn <- list(
    name = "Lataa kuva (pieni)",
    icon = dl_icon("twitter-square"),
    click = JS(js_string(889,500,"pieni",png_layout$sm)))

  dl_string <- (function() {
    row.data <- p$data |> drop_na() |> pmap(function(...) {
      as.character(list(...)) |> str_replace_all(c(";"=",","'"="’")) |> str_c(collapse = ";")
    }) |> unlist() |> str_c(collapse = "\\n")
    col.names <- names(p$data) |> str_replace("csv\\.data\\.tiedot","tiedot") |> str_c(collapse = ";")
    str_c(col.names,"\\n",row.data)
  })()


  data_dl_btn <- list(
    name = "Lataa tiedot",
    icon = dl_icon("file-csv"),
    click = JS(str_c("
          function(gd) {
            let text = '",dl_string,"';
            //for(var i = 0; i < gd.data.length; i++){
              //console.log(gd.data[i])
              //var array1 = gd.data[i].y
              //array1.forEach(element => console.log(element));
              //console.log((gd.data[i].y))
              //text = text + gd.data[i].name + ';' + gd.data[i].x + '\\n';
              //text = text + gd.data[i].name + ';' + gd.data[i].y + '\\n';
            //};
            var blob = new Blob([text], {type: 'text/plain;charset=UTF-8'});
            var a = document.createElement('a');
            const object_URL = URL.createObjectURL(blob);
            a.href = object_URL;
            a.download = '",dl_title,"_data.csv';
            document.body.appendChild(a);
            a.click();
            URL.revokeObjectURL(object_URL);
          }
   "))
  )

  p |> config(
    displaylogo = FALSE,
    modeBarButtons = list(list(
      dl_twitter_btn,
      dl_btn,
      dl_conference_btn,
      data_dl_btn,
      tosidata_btn
    ))
  )
}

#' @importFrom plotly layout
# ptt_plot_set_ticks <- function(p, font,ticktypes) {
#   p |>
#     layout(xaxis=list(tickfont = font,
#                       mirror = TRUE,
#                       ticks = 'outside',
#                       type = "date",
#                       tickformatstops = list(
#                         list(
#                           dtickrange = list(NULL, 604800000),
#                           value = "%d.%m.%Y"
#                         ),
#                         list(
#                           # end is year in milliseconds
#                           dtickrange = list(604800000, 3.15e10),
#                           value = "%m/%Y"
#                         ),
#                         list(
#                           dtickrange = list(3.15e10, NULL),
#                           value = "%Y"
#                         )
#                       ),
#                       showline = TRUE),
#            yaxis=list(tickfont = font,
#                       tickformat = ",.3~r",
#                       ticksuffix = " ",
#                       mirror = TRUE,
#                       ticks = 'outside',
#                       showline = TRUE))
#
# }
ptt_plot_set_ticks <- function(p, font, ticktypes) {
  set_ticks <- function(ticktype) {
    if (ticktype == "date") {
      list(tickfont = font,
           mirror = F,
           ticks = F,
           type = "date",
           tickformatstops = list(
             list(
               dtickrange = list(NULL, 604800000),
               value = "%d.%m.%Y"
             ),
             list(
               # end is year in milliseconds
               dtickrange = list(604800000, 3.15e10),
               value = "%m/%Y"
             ),
             list(
               dtickrange = list(3.15e10, NULL),
               value = "%Y"
             )
           ),
           showline = TRUE
           )
    } else if (ticktype == "double") {
      list(tickfont = font,
           tickformat = ",.3~f",
           ticksuffix = " ",
           mirror = FALSE,
           ticks = 'outside',
           showline = TRUE)
    } else if (ticktype == "character") {
      font$size <- font$size - 4
      list(tickfont = font,
           ticksuffix = " ",
           tickmode = "linear",
           mirror = F,
           type = "category",
           ticks = 'outside',
           showline = F)
    }

  }
  p |>
    layout(xaxis= set_ticks(ticktypes$x),
           yaxis= set_ticks(ticktypes$y))

}

#' @importFrom plotly layout
ptt_plot_set_margin <-function(p, margin) {

  if (!is.list(margin)) {
    stop("Insert plot margins as list (default is list(t,r,b,l,pad))\nNote that top and bottom margins will be currently ignored but programmatically set instead.", call. = F)
  } else if (any(!names(margin) %in% c("t","r","b","l","pad")) | any(!is.double(unlist(margin)))) {
    stop("All plot margins must be of double type, and named one or more of t, r, b, l or pad.\nNote that top and bottom margins will be currently ignored but programmatically set instead.", call. = F)
  } else {
    p |>
      layout(
        margin = margin,
        autosize = T,
        dragmode = FALSE
      )
    # p
  }
}

#' @importFrom plotly layout
#' @importFrom RCurl base64Encode
ptt_plot_add_logo <- function(p){

  image_file <- system.file("image", "ptt-logo.png", package = "pttrobo")
  txt <- base64Encode(readBin(image_file, "raw", file.info(image_file)[1, "size"]), "txt")
  p |> plotly::layout(
    images = list(
      source = paste('data:image/png;base64', txt, sep=','),
      xref = "paper",
      yref = "paper",
      x = 1,
      sizex = 1,
      sizey = 1,
      xanchor="right",
      yanchor = "bottom"
    )
  )
}

#' @importFrom plotly layout
#' @importFrom dplyr case_when
ptt_plot_add_rangeslider <- function(p, enable = F, height = 0.1, slider_range = NULL) {
  if(enable == T) {
    height <- case_when(height > 0.5 ~ 0.5, height < 0.1 ~ 0.1, TRUE ~ height)
    p |> rangeslider(slider_range[1], slider_range[2], thickness = height)
  } else { p }
}

#' @importFrom dplyr case_when
#' @importFrom stringr str_length
#' @importFrom plotly plot_ly
#' @importFrom lubridate as_date today
ptt_plot_config <- function(p,
                            title, subtitle = "", caption,
                            font_color = "#696969",
                            font_size = 14,
                            legend_position, legend_orientation,
                            tick_color, grid_color,
                            height, width = 800,
                            margin = NA,
                            zeroline = F,
                            axis_range = list(x = c(NA,NA), y = c(NA,NA)),
                            enable_rangeslider = list(rangeslider = F, max = as_date(today)),
                            ticktypes = list(x = "time", y = "double")) {

  if(missing(title) | missing(caption)) {
    stop("Title and caption must be strings, or NA for no plot title or plot caption.", call. = F)
  }

  if(!is.logical(enable_rangeslider$rangeslider) & !is.character(enable_rangeslider$rangeslider)) {
    stop("Rangeslider must be TRUE, FALSE or a string interpretable as date, eg. \"2015-01-01\".", call. = F)
  } else if (is.logical(enable_rangeslider$rangeslider)) {
    enable_rangeslider <- enable_rangeslider$rangeslider
    slider_range <- NULL
  } else if (is.character(enable_rangeslider$rangeslider)) {
    if (is.na(suppressWarnings(as_date(enable_rangeslider$rangeslider)))) {
      stop("Rangeslider must be TRUE, FALSE or a string interpretable as date, eg. \"2015-01-01\".", call. = F)
    } else {
      slider_range <- list(enable_rangeslider$rangeslider, enable_rangeslider$max)
      enable_rangeslider <- T
    }
  }

  if(!is.list(margin)) {
    if(is.na(margin)) {
      margin <- list(t = 0, r = 20, b = 0)
    }
  }

  main_font <- list(size = font_size, family = "sans-serif", color = font_color)
  title_font <- list(size = round(font_size*1.3), family = "sans-serif", color = font_color)
  caption_font <- list(size = round(font_size*1), family = "sans-serif", color = font_color)

  rangeslider_size <- 0.1

  png_attrs <- (function(small_ht = 500, large_ht = 720) {
    font_sizing_lg <- list(title = 31, main = 24, caption = 19)
    font_sizing_sm <- list(title = 23, main = 18, caption = 14)
    list(sm = list(font_sizing = font_sizing_sm),
         lg = list(font_sizing = font_sizing_lg))
  })()

  p$enable_rangeslider <- list(enable = enable_rangeslider, size = rangeslider_size, range = slider_range)
  p$add_zeroline <- zeroline
  p$png_attrs <- png_attrs
  p |>
    ptt_plot_attach_js(title, subtitle) |>
    ptt_plot_set_defaults(axis_range) |>
    ptt_plot_set_grid(grid_color) |>
    ptt_plot_set_modebar(title, p$subtitle, png_attrs) |>
    ptt_plot_set_ticks(main_font, ticktypes) |>
    ptt_plot_set_margin(margin) |>
    #ptt_plot_add_logo() |>
    ptt_plot_set_legend(legend_position, legend_orientation, main_font) |>
    ptt_plot_set_title(title, subtitle, title_font) |>
    ptt_plot_set_caption(caption, caption_font) |>
    ptt_plot_add_zeroline(zeroline) |>
    ptt_plot_add_rangeslider(enable_rangeslider, rangeslider_size, slider_range = slider_range)
}


#' @importFrom plotly layout
#' @importFrom stringr str_extract
ptt_plot_set_legend <- function(p, position, orientation, font) {
  if (is.na(position)) {
    p |> layout(showlegend = F)
  } else if (!position %in% c("right","bottom")) {
    stop("Position must be one of \"right\", \"left\", or NA")
  } else if (!orientation %in% c("vertical","horizontal","auto")) {
    stop("Orientation must be one of \"horizontal\", \"vertical\", or \"auto\"")
  } else {
    x.pos <- ifelse(position == "right", 100, 0)
    y.pos <- ifelse(position == "right", 1, 0) #-0.05
    orientation <- case_when(orientation == "auto" ~ ifelse(position == "right", "v","h"), TRUE ~ str_extract(orientation, "^(v|h)"))
    p |> layout(
      showlegend = T,
      legend = list(font = font,
                    bgcolor = 'rgba(0,0,0,0)',
                    x = x.pos, y = y.pos,
                    traceorder = "normal",
                    orientation = orientation,
                    xanchor = "left",
                    yanchor = "bottom"))
  }
}


#' @importFrom plotly layout
ptt_plot_set_caption <- function(p, caption, font) {
  if(is.na(caption)) {
    p
  } else if (!is.character(caption)) {
    stop("Caption and caption footer must be a string, or caption = NA for no plot caption.", call. = F)
  } else {
    font$size <- round(font$size * 0.8)
    p |>
      layout(
        annotations = list(
          x = 0, text = caption, align = "left",
          showarrow = F, xref = 'paper', yref = "paper",
          xanchor='left', yanchor = 'bottom', xshift=0, yshift=0,
          font = font
        )
      )
  }
}

#' @importFrom plotly layout
#' @importFrom htmltools tag HTML
ptt_plot_set_title <- function(p, title, subtitle, font) {
  if (is.na(title)) {
    p
  } else if (!is.character(title) || !is.character(subtitle)) {
    stop("Title and subtitle must be strings, or title = NA for no plot title.", call. = F)
  } else {
    p <- p |>
      layout(
        title = list(
          text = paste0(
            "<span><b>", title, "</b>",
            tags$span(HTML(str_c("<br>",subtitle)), style = "font-size: 75%"),"</span>"
          ),
          font = font,
          xanchor = "left",
          x = 0,
          xref = "paper")
      )
  }
}

#' @importFrom plotly layout
ptt_plot_set_axis_labels <- function(p, label_x = NA, label_y = NA) {
  if (any(!is.na(c(label_x, label_y)))||any(is.null(c(label_x, label_y)))) {
    if(!any(is.character(na.omit(c(label_x, label_y))))) {
      stop("Axis labels must be strings or NA.", call. = F)
    }
  }
  p |>
    layout(
      xaxis = list(title = label_x),
      yaxis = list(title = label_y)
    )
}

#' @importFrom plotly layout
ptt_plot_add_zeroline <- function(p, z) {
  if(!is.logical(z$zeroline) & !is.double(z$zeroline)) {
    stop("Zeroline must be TRUE, FALSE or of type double.", call. = F)
  } else if (z$zeroline == F & !is.numeric(z$zeroline)) {
    p
  } else {
    zero_line <- ifelse(z$zeroline == T, 0, z$zeroline)
    p |> layout(shapes= list(type = "line", x0 = z$xrange$min, x1 = z$xrange$max, xref = "x", y0 = zero_line, y1 = zero_line, yref = "y", layer = "below", line = list(width = 2))) |>
      onRender(jsCode = "
function(gd, params, data) {
let zeroline_relayout = {'shapes[0].x0': gd.layout.xaxis.range[0], 'shapes[0].x1': gd.layout.xaxis.range[1]}
Plotly.relayout(gd, zeroline_relayout)

gd.on('plotly_afterplot', function() {
  var line_label = data.zeroline
  let yticks = $(gd).find('g.ytick text')
  let zeroline = $(gd).find('path.zl')
  if(line_label == 0) {
    if (zeroline.length > 0) {
    zeroline[0].style['stroke'] = 'black'
    }
  } else {
  let label_translate
  if (zeroline.length > 0) { zeroline[0].style['stroke'] = 'rgb(232, 232, 232)' };
  yticks.filter(function(d, i) {
  if(this.textContent.trim().replace(',','.').replace('−','-').replace(' ','') == line_label) {
  label_translate = i.getAttribute('transform')
    let lines = $(gd).find('path.ygrid')
    lines.filter(function(d, i) {
    if(i.getAttribute('transform') == label_translate) {
      i.style['stroke'] = 'black'
    }
    })
  }
  })
  }

})
}
                                                         ", data = list(zeroline = zero_line))
  }
}

#' @importFrom htmltools tags
#' @importFrom htmlwidgets appendContent onRender
#' @importFrom RCurl base64Encode
#' @importFrom stringr str_c str_extract_all str_replace_all str_squish str_wrap
ptt_plot_attach_js <- function(p, title, subtitle) {
  split_title <- list(
    str_c("<span><b>",title,"</b><span style=\"font-size: 75%\"><br>",subtitle,"</span></span>"),
    str_c("<span><b>",str_replace(str_wrap(p$title, round((p$title %>% str_length())/2)),"\n","<br>"),"</b><span style=\"font-size: 75%\"><br>",subtitle,"</span></span>"))
  # dep <- htmltools::htmlDependency("relayout", "0.1", src = c(href= system.file("www/js", package = "panoshinta")),  script = "relayout.js")
  # p$dependencies <- c(p$dependencies, list(dep))
  # if(!shiny::isRunning()) {
  js_file <- system.file("www", "js", "relayout.js", package = "pttrobo")
  css_file <- system.file("www", "css", "style.css", package = "pttrobo")
  base_string <- base64Encode(readBin(js_file, "raw", file.info(js_file)[1, "size"]), "txt")
  css_string <- base64Encode(readBin(css_file, "raw", file.info(css_file)[1, "size"]), "txt")
  p <- appendContent(
    p,
    tagList(
      tags$script(src = str_c('data:application/javascript;base64', base_string, sep=',')),
      tags$link(rel = "stylesheet", type = "text/css", href = str_c('data:text/css;base64', css_string, sep=',')))
  )
  # }
  rangeslider_sums <- F
  if(p$plot_mode == "relative" && any(p$trace_types == "bar")) { rangeslider_sums = T }
  p %>%
    onRender(jsCode = str_c("
                        function (gd, params, data){
                        let legendFontsize = 0;
                        if ('legend' in gd.layout) { legendFontsize = gd.layout.legend.font.size };
                        let alt_title = data.splitTitle;
                        setVerticalLayout({'width': true}, gd, legendFontsize, alt_title);
                        gd.on('plotly_relayout',function(eventdata, lf = legendFontsize) {
                        plotlyRelayoutEventFunction(eventdata, gd, lf, alt_title, data.rangesliderSums);
                        });
                        }"), data = list(splitTitle = split_title, rangesliderSums = rangeslider_sums))
}


#' @importFrom stringr str_subset
ptt_plot_hovertemplate <- function(specs) {

  hovertemplate_freq <- function(f) {
    if (is.null(f)) { "%Y-%m-%d" } else {
      switch(f,
             "Annual" = "%Y",
             "Quarterly" = "%YQ%q",
             "Monthly" = "%Y-%m-%d",
             "Weekly" = "%YW%V",
             "Daily" = "%d.%m.%Y",
             "%Y-%m-%d"
      )
    }
  }

  if (is.null(specs)) {
    NA
  } else if (!is.list(specs)) {
    stop("Hovertext must be either a list with any of \"rounding\", \"unit\", \"extra\" or \"dateformat\", or NULL", call. = F)
  } else if (!any(c("rounding","unit","","extra", "dateformat") %in% names(specs))) {
    stop("Hovertext must be either a list with any of \"rounding\", \"unit\", \"extra\" or \"dateformat\", or NULL", call. = F)
  } else {
    specs_template <- list(rounding = 1, unit = "", extra = "", dateformat = hovertemplate_freq("Monthly"))
    for (spec.name in (names(specs) |> str_subset("^(rounding|unit|extra|dateformat)$"))) {
      if(spec.name == "rounding") {
        if ((specs$rounding)%%1!=0) { stop("Hovertext rounding must be an integer.", call. = F) }
      } else if(spec.name == "dateformat") {
        if (is.null(specs$dateformat)) {
          specs$dateformat <- hovertemplate_freq(specs$dateformat)
        } else if (!is.character(specs$dateformat)) {
          stop("Hovertext dateformat must be one of \"Annual\", \"Quarterly\", \"Monthly\", \"Weekly\" or \"Daily\", or NULL.", call. = F)
        } else if (!(specs$dateformat %in% c("Annual", "Quarterly","Monthly","Weekly","Daily"))) {
          stop("Hovertext dateformat must be one of \"Annual\", \"Quarterly\", \"Monthly\", \"Weekly\" or \"Daily\", or NULL.", call. = F)
        } else {
          specs$dateformat <- hovertemplate_freq(specs$dateformat)
        }
      } else if (!is.character(specs[[spec.name]])) {
        stop(str_c("Hovertext ",spec.name," must be a string.", call. = F))
      }
      specs_template[[spec.name]] <- specs[[spec.name]]
    }
    paste0("%{text}<br>%{y:.",specs_template$rounding,"f} ",specs_template$unit,"<br>%{x|",specs_template$dateformat,"}",ifelse(specs_template$extra == "", "", paste0("<br>",str_c(specs_template$extra, collapse = " "))),"<extra></extra>")
  }
}


#' Gives a vector of desired length of colors.
#'
#' Outputs a vector of colors.
#'
#' @param n_unique How many colors are needed.
#' @param color_vector Optional. A vector or colors.
#' @param accessibility_params Placeholder for accessibility features.
#' @return plotly object
#' @return Vector of colors.
#' @export
#' @importFrom grDevices colorRampPalette
#' @importFrom plotly plot_ly

ptt_plot_set_colors <- function(n_unique, color_vector, accessibility_params) {
  ptt_vihrea <- "#009346"
  ptt_sininen <- "#2f7ab9"
  ptt_ruskea <- "#C36B0D"
  ptt_keltainen <- "#FFCC00"
  ptt_white <- "white"
  # ptt_dark_grey <- "#696969"
  # ptt_light_grey <- "#E8E8E8"
  ptt_cols <- c(ptt_vihrea, ptt_sininen, ptt_ruskea, ptt_keltainen)

  if(n_unique <= 4) {
    cols <- ptt_cols[1:n_unique]
  } else {
    cols <- colorRampPalette(colors = ptt_cols)(n_unique)
  }
  cols# |> alter_color_for_accessibility() ## tähän tulee saavutettavuuskoodi
}

ptt_plot_get_frequency <- function(d) {
  d_attrs <- attributes(d)
  tf <- if(is.null(d_attrs$frequency)) {
    message("No frequency attribute detected for hovertext time format, resorting to default %Y/%m/%d.")
    NULL
  } else if (is.list(d_attrs$frequency)) {
    if(is.null(d_attrs$frequency$en)) {
      message("No frequency attribute detected for hovertext time format, resorting to default %Y/%m/%d.")
      NULL
    } else{
      as.character(d_attrs$frequency$en)
    }
  } else {
    as.character(d_attrs$frequency)
  }
  tf
}

ptt_plot_set_highlight <- function(highlight, df) {
  if(is.null(highlight)) {
    T
  } else if (is.double(highlight)) {
    max(df$value, na.rm = T) >= highlight
  } else if (is.list(highlight)) {
    if (!all(c("value",".fun") %in% names(highlight))) {
      stop("Highlight must be NA, double, or a list with \"value\" and \".fun\"!\n Value limits what is shown in legend and given a color, .fun is the function used (default is max).")
    } else {
      highlight$.fun(df$value, na.rm = T) >= highlight$value
    }
  } else {
    stop("Highlight must be NA, double, or a list with \"value\" and \".fun\"!\n Value limits what is shown in legend and given a color, .fun is the function used (default is max).")
  }
}

#' @importFrom stringr str_length
ptt_plot_are_colors <- function(x) {
  (str_detect(toupper(x), "#[0-9A-F]{6}") | x %in% colors()) %>% replace_na(F)
}

#' Creates a plotly object with visual specifications of ptt.
#'
#' Outputs a plotly object.
#'
#' @param d Data for plotting (Tibble).
#' @param grouping Tibble column from tibble d to use for grouping (Unquoted string).
#' @param title,subtitle,caption labeling for plot
#' @param legend_orientation,legend_position Legend positioning.
#' @param margin Plot margins if calculated margins do not work (List).
#' @param font_color,grid_color,font_size Plot background element colors and font sizes.
#' @param zeroline Determines zeroline inclusion (Logical or double).
#' @param rangeslider Determines rangeslider inclusion (Logical).
#' @param axis_limits Determines the limits of the axes (list(x = c(NA,NA), y = c(NA,NA)))".
#' @param hovertext A list describing hovertext items "list(rounding = 1, unit = "%", extra = "(ennuste)")".
#' @param highlight Either NULL, a double that limits, or a function that returns a logical determining if a given trace is included in legend and assigned a color.
#' @param plot_type Determines the trace type for either the whole plot, or for all variables defined by grouping as name-value pairs (Character vector).
#' @param plot_mode Determines the barmode for a barplot. Disregarded for scatterplots. (Character).
#' @param trace_color Trace color for all traces. Either a character string or a character vector of name-value pairs interpretable as colors (Character vector).
#' @param line_width Line width for line plots. Either a double or a double vector of name-value pairs (Double vector).
#' @param height Height of the plot.
#' @return plotly object
#' @examples
#' d <- ptt_data_robo_l("StatFin/kan/ntp/statfin_ntp_pxt_132h.px") |>
#'   dplyr::filter(stringr::str_detect(taloustoimi, "B1GMH|P3KS14_S15"), tiedot == "Kausitasoitettu ja työpäiväkorjattu sarja, viitevuosi 2015, miljoonaa euroa", lubridate::year(time) >= 2010) |>
#'   dplyr::group_by(taloustoimi) |>
#'   dplyr::mutate(value = ((value/ lag(value, 4)) -1) * 100) |>
#'   dplyr::ungroup() |>
#'   dplyr::mutate(tiedot = dplyr::case_when(stringr::str_detect(taloustoimi, "B1GMH") ~ "BKT", TRUE ~ "Yksityinen kulutus") |> forcats::as_factor()) |>
#'   tidyr::drop_na()
#'   p <- d |> ptt_plot(tiedot, "BKT ja kulutus", subtitle = "Vuosimuutos",
#'   caption =  "Lähde: Tilastokeskus ja PTT",
#'   rangeslider = "2015-01-01",
#'   zeroline = T)
#'   p
#' @export
#' @importFrom plotly plot_ly add_trace
#' @importFrom rlang enquo as_name set_names
#' @importFrom dplyr group_split coalesce
#' @importFrom stringr str_length str_replace str_c


ptt_plot <- function(d,
                     grouping,
                     title,subtitle = "",
                     caption,
                     legend_orientation = "auto",
                     legend_position = "bottom",
                     margin = NA,
                     font_color = "#696969",
                     grid_color = "#E8E8E8",
                     trace_color = NULL,
                     highlight = NULL,
                     zeroline = F,
                     rangeslider = FALSE,
                     line_width = 4,
                     font_size = 14,
                     hovertext,
                     axis_limits = list(x = c(NA,NA), y = c(NA,NA)),
                     plot_type = "scatter",
                     plot_mode = "dodge",
                     height = 550,
                     facet_split,
                     ...
){


  if(missing(d) || missing(grouping)){
    stop("Data and unquoted grouping variable are needed!\nFor example: ptt_plot(a_tibble, grouping=tiedot)", call. = F)
  }

  if(missing(hovertext)) {
    d_attrs <- attributes(d)
    tf <- ptt_plot_get_frequency(d)
    hovertext <- list(rounding = 1, unit = "", extra = "", dateformat = tf)
  } else if (!"dateformat" %in% names(hovertext)) {
    hovertext$dateformat <- ptt_plot_get_frequency(d)
  }

  if(!missing(facet_split)) {
    facet_split <- enquo(facet_split)
    message("PREDICTION TRACES AND SECONDARY TRACES WILL NOT WORK PROPERLY WITH FACETED PLOTS!")
    if(rangeslider == T | zeroline == T | any(!is.na(axis_limits$y))) message("Rangeslider, zeroline and y-axis range are not currently enabled for faceted plots.")
    rangeslider <- F
    zeroline <- F
    ymin <- min(d$value)
    ymax <- max(d$value)
    axdif <- diff(c(ymin, ymax)) * 0.04
    ymin <- ymin - axdif
    ymax <- ymax + axdif
    axis_limits$y <- c(ymin, ymax)
  }

  grouping <- enquo(grouping)

  if(plot_mode == "horizontal") {
    if(is.null(names(plot_mode))) { stop("Horizontal plot mode needs the name of the y-axis categorial variable as the name of plot mode (ie. \"(c('tavara' = 'horizontal'\")", call. = F) }
    xaxis <- "value"
    yaxis <- names(plot_mode)
    ticktypes <- list(x="double", y = "character")
  } else {
    xaxis <- "time"
    yaxis <- "value"
    ticktypes <- list(x="date",y = "double")
  }

  if(!is.factor(d[[as_name(grouping)]])) {
    d[[as_name(grouping)]] <- fct_inorder(d[[as_name(grouping)]])
  }

  d <- d|> group_by(!!grouping) %>% filter(!all(is.na(value))) |> ungroup() |> droplevels()

  unique_groups <- d[[as_name(grouping)]] |> unique() |> sort()

  if(!all(plot_type %in% c("scatter","bar"))) {
    stop("Plot type must be \"scatter\" or \"bar\", or a vector of name_value pairs!", call. = F)
  } else if (length(plot_type) == 1 & is.null(names(plot_type))){
    d <- d |> mutate(plot.type = plot_type)
  } else if (!all(unique_groups %in% names(plot_type))) {
    stop(str_c("All variables in column \"",as_name(grouping),"\" must have a corresponding plot type!"), call. = F)
  } else {
    d <- mutate(d, plot.type = str_replace_all(!!grouping, plot_type))
  }

  if(!all(typeof(line_width) == "double")) {
    stop("Line width must be a double, or a double vector of name_value pairs!", call. = F)
  } else if (length(line_width) == 1 & is.null(names(line_width))){
    d <- d |> mutate(line.width = line_width)
  } else if (!all(unique_groups %in% names(line_width)) & !(".other" %in% names(line_width)) ) {
    stop(str_c("All variables in column \"",as_name(grouping),"\" must have a corresponding line width, or key \".other\" must be included!"), call. = F)
  } else {
    missing_groups <- unique_groups %>% subset(!. %in% names(line_width))
    if(length(missing_groups) > 0) {
      detected_widths <- map2(unname(line_width), names(line_width), function(lw,nm) {
        miss <- missing_groups %>% subset(str_detect(., str_c(nm, collapse = "|")))
        rep(lw, length(miss)) %>% setNames(miss)
      }) %>% purrr::compact() %>% unlist()
      line_width <- c(line_width, detected_widths)
    }
    d <- mutate(d, line.width = line_width[as.character(!!grouping)] %>% dplyr::coalesce(line_width[".other"]))
  }
  color_vector <- ptt_plot_get_color_vector(trace_color, unique_groups, highlight, d, grouping)

  if(!missing(facet_split)) {
    p <- ptt_plot_get_facet_plot(d, facet_split, height, grouping, plot_type, trace_color, highlight, color_vector, grid_color, hovertext, plot_mode, font_size, font_color, ticktypes, axis_limits)
  } else {
    p <- ptt_plot_get_plot(d, xaxis, yaxis, height, grouping, plot_type, trace_color, highlight, color_vector, grid_color, hovertext, plot_mode)
  }

  # print(plot_mode)
  p$data <- ptt_plot_transform_data_for_download(d, grouping, facet_split, plot_mode)

  p$elementId <- str_c("widget",runif(1)) |> str_replace("0\\.","-")
  p$color_vector <- color_vector
  p$hover_template <- hovertext
  p$legend_ranks <- ((levels(unique_groups) |> factor() |> as.numeric())*100) |> set_names(as.character(levels(unique_groups)))
  p$title <- title
  p$subtitle <- subtitle
  p$trace_types <- (function() {
    traces <- distinct(d, !!grouping, plot.type)
    traces$plot.type |> set_names(traces[[as_name(grouping)]])
  })()
  p$plot_mode <- plot_mode
  p$line_width <- line_width

  maxtime <- max(d$time)
  p <- p |>
    ptt_plot_config(title = title, subtitle = subtitle, caption = caption,
                    font_color = font_color, font_size = font_size,
                    legend_position = legend_position, legend_orientation = legend_orientation,
                    tick_color = font_color, grid_color = grid_color, margin = margin,
                    height = height,
                    axis_range = axis_limits,
                    zeroline = list(zeroline = zeroline, xrange = list(min = min(d$time), max = maxtime)),
                    enable_rangeslider = list(rangeslider = rangeslider, max = maxtime),
                    ticktypes = ticktypes)

  ## add labels for facet plot. Has to be done here for the relayout js to work properly for captions.
  if(!missing(facet_split)) {
    yloc <- max(d$value)
    split_facet <- group_split(d,!!facet_split)
    for(i in seq(length(split_facet))) {
      xloc <- split_facet[[i]]$time %>% unique() %>% sort() %>% median
      ann_text <- split_facet[[i]][[as_name(facet_split)]] %>% unique() %>% str_pad(width = 10, side = "both", pad = " ")
      p <- p %>%
        layout(annotations =
                 list(text = ann_text, yref = str_c("y",i), xref = str_c("x",i), showarrow = F, y = yloc, x = xloc, bgcolor = "white", borderwidth = 1, borderpad = 4, bordercolor = "black"))
    }
  }

  p

}


#' Add prediction traces to an existing ptt_plot.
#'
#' Outputs a plotly object.
#'
#' @param p Plotly object created with ptt_plot to add prediction traces to.
#' @param pred_data Tibble in ptt prediction data format.
#' @param grouping Tibble column used for grouping in plot, should be labeled the same as data used for parent ptt_plot.
#' @param n_obs Number of observations (counted from the latest) used from the prediction set pred_data.
#' @param showlegend,with_labs Controls prediction trace legend. Hovertemplate takes labeling based on with_labs.
#' @param hovertext A list describing hovertext items "list(rounding = 1, unit = "%", extra = "(ennuste)")".
#' @param value_multiplier A number. Value of 0.001 would cause values to be divided by 1000, value of 1000 would cause values to be multiplied by 1000 hovertext items "list(rounding = 1, unit = "%", extra = "(ennuste)")".
#' @param custom_pred_data A boolean. If set to true, pred_data is required to be a dataframe/tibble with columns, year, sarja_nmi and value. With two prediction values per sarja_nmi.
#' @return plotly object
#' @examples
#' e <- readxl::read_excel("ptt_ennusteet_KT.xlsx") |> dplyr::filter(stringr::str_detect(filter, "B1GMH|P3KS14"))
#' p <- p |> ptt_plot_add_prediction(e)
#' p
#' @importFrom rlang enquo as_name
#' @importFrom tidyr uncount pivot_longer
#' @importFrom dplyr slice_tail
#' @importFrom plotly plot_ly add_lines
#' @importFrom stringr str_replace
#' @importFrom purrr reduce map_dfr
#' @importFrom lubridate floor_date years
#' @export
ptt_plot_add_prediction <- function(p,
                                    pred_data,
                                    grouping = sarja_nmi,
                                    n_obs = 2,
                                    with_labs = T,
                                    showlegend = F,
                                    hovertext = list(rounding = 1, unit = "", extra = "(ennuste)", dateformat = "Annual"),
                                    value_multiplier = 1,
                                    custom_pred_data = FALSE,
                                    satovuosi = FALSE
) {
  grouping <- enquo(grouping)

  months_shift <- if (satovuosi) 6 else 0

  if (custom_pred_data == FALSE){
    pred_series <- pred_data |>
      filter(!!grouping %in% names(p$color_vector)) |>
      mutate(across(matches("[0-9]{4}"), ~ as.double(.x))) |>
      pivot_longer(cols = matches("[0-9]{4}"), names_to = "year") |>
      select(year, !!grouping, value) |> group_by(!!grouping) |> slice_tail(n = n_obs) |>
      mutate(count = 2) |> uncount(count) |> group_by(year) |>
      mutate(
        time = paste0(year, c("-02-01","-11-01")) |> lubridate::as_date(),
        year = lubridate::as_date(paste0(year, c("-01-01")))) |> mutate(time = time + months(months_shift)) |>
      ungroup() |>
      relocate(value, .after = time) |>
      mutate(value = value * value_multiplier)
  } else {
    pred_series <- pred_data |>
      mutate(count = 2) |> uncount(count) |> group_by(year) |>
      mutate(
        time = paste0(year, c("-02-01","-11-01")) |> lubridate::as_date(),
        year = lubridate::as_date(paste0(year, c("-01-01")))) |> mutate(time = time + months(months_shift)) |>
      ungroup() |>
      relocate(value, .after = time) |>
      mutate(value = value * value_multiplier)
  }

  line_width <- p$line_width
  pred_series <- mutate(pred_series, line.width = (if(length(line_width) == 1) { line_width } else { line_width[as.character(!!grouping)] }) %>% dplyr::coalesce(line_width[".other"]))
  range.slider <- p$enable_rangeslider
  range.slider$range[[2]] <- max(range.slider$range[[2]],pred_series$time)
  plot.mode <- p$plot_mode
  pred_series <- pred_series |> droplevels() |>
    arrange(year) |>
    # group_by(year, time) |> mutate(barmax = cumsum(value), barmin = replace_na(lag(barmax),0)) |> ungroup() |>
    arrange(!!grouping) %>%
    mutate(plot.type = str_replace_all(!!grouping, p$trace_types)) |> group_by(year, !!grouping) |> group_split()
  color_vector <- p$color_vector |> farver::decode_colour() |> farver::encode_colour(alpha = 0.5)
  pred_groups <- (pred_series |> reduce(bind_rows))[[as_name(grouping)]] |> unique()
  if(!all(pred_groups %in% names(color_vector))) {
    stop("All prediction traces must have a correspondingly named trace in original plot.", call. = F)
  }
  legend.items <- c()
  for (s in pred_series) {
    s.name <- unique(s[[as_name(grouping)]]) %>% as.character()
    s.level <- p$legend_ranks[s.name]
    s.linewidth <- unique(s$line.width)
    show.legend <- ifelse(!s.name %in% legend.items, showlegend, F)
    legend.items <- c(legend.items, s.name) |> unique()
    legend.rank <- s.level * 1.1 + 1
    s.type <- unique(s$plot.type)
    if(s.type == "bar") {

      s <- s %>% mutate(time = year) %>% select(-year) %>% distinct()
      template <- ptt_plot_hovertemplate(hovertext) %>% str_replace("\\{text\\}","\\{customdata\\}")

      p <- p |>
        add_trace(y = s$value , x = s$time, text = NA, type = "bar",
                  color = I(color_vector[s.name]),
                  name = ifelse(with_labs == T, str_c(s.name,", ennuste"), "Ennuste"),
                  legendgroup = s.name,
                  hoverinfo = NA,
                  texttemplate = NA,
                  customdata = s.name,
                  offsetgroup = s.name,
                  legendrank = legend.rank,
                  showlegend = show.legend,
                  hovertemplate = template)
    } else {
      p <- p |>
        add_trace(y = s$value , x = s$time, text = s[[as_name(grouping)]], type = "scatter", mode = "lines",
                  line = if(s.type == "scatter") { list(width = s.linewidth) } else { NULL },
                  color = I(color_vector[s.name]),
                  name = ifelse(with_labs == T, str_c(s.name,", ennuste"), "Ennuste"),
                  legendgroup = s.name,
                  hoverinfo = text,
                  legendrank = legend.rank,
                  showlegend = show.legend,
                  hovertemplate = ptt_plot_hovertemplate(hovertext))
    }
  }
  pred_d <- pred_series |> map_dfr(~.x) |>
    mutate(time = year) %>% select(-year) %>% distinct() %>%
    rename(csv.data.tiedot = !! rlang::sym(rlang::quo_name(grouping))) |>
    select(csv.data.tiedot, time, value) |>
    distinct(csv.data.tiedot, time, value) |>
    mutate(
      csv.data.tiedot = str_c(csv.data.tiedot, ", ennuste"),
      across(everything(), ~ as.character(.x)),
      value = str_replace(value, "\\.",",")
    )
  p$data <- p$data |>
    bind_rows(pred_d) |>
    arrange(time, csv.data.tiedot)
  p |>
    ptt_plot_add_rangeslider(enable = range.slider$enable, height = range.slider$size, slider_range = range.slider$range) |>
    ptt_plot_set_modebar(p$title, p$subtitle, p$png_attrs, T)
}


#' Add secondary traces of existing traces with reduced linewidth to an existing ptt_plot.
#'
#' Outputs a plotly object.
#'
#' @param p Plotly object created with ptt_plot to add prediction traces to.
#' @param secondary_data Tibble with secondary variables of one grouping in the parent ptt_plot object.
#' @param relates_to The name of the grouping that the secondary data relates.
#' @param grouping Tibble column used for grouping in plot, should be labeled the same as data used for parent ptt_plot.
#' @param hovertext Uses parent ptt_plot specification if undefined. A list describing hovertext items "list(rounding = 1, unit = "%", extra = "(ennuste)", dateformat = "%Y-%m-&d")".
#' @param showlegend A locigal to show legend for secondary trace.
#' @return plotly object
#' @examples
#' d2 <- d |> dplyr::filter(tiedot == "BKT") |> dplyr::mutate(value = statfitools::trend_series(value, time)) |> dplyr::mutate(tiedot = "esimerkkisarja")
#  p |> ptt_plot_add_secondary_traces(d2, BKT, tiedot)
#' @export
#' @importFrom tidyr uncount pivot_longer
#' @importFrom dplyr slice_tail
#' @importFrom forcats fct_inorder
#' @importFrom plotly plot_ly add_lines
#' @importFrom stringr str_replace

ptt_plot_add_secondary_traces <-
  function(p, secondary_data, relates_to, grouping,
           hovertext, showlegend = TRUE) {

    if(showlegend == T) { message("Secondary trace showlegend == T does not currently perform as expected.") }

    grouping <- enquo(grouping)

    if (missing(relates_to) | missing(secondary_data)) {
      stop("Define the relation to parent ptt_plot by providing both the data with the secondary data and the relates_to variable.", call. = F)
    }

    relates_to <- as_name(enquo(relates_to))

    if(!relates_to %in% names(p$color_vector)) {
      stop("Provided relates_to not in parent ptt_plot variables!", call. = F)
    }

    if (missing(hovertext)) { hovertext <- p$hover_template }

    d <- droplevels(secondary_data)

    if(!is.factor(d[[as_name(grouping)]])) {
      d[[as_name(grouping)]] <- fct_inorder(d[[as_name(grouping)]])
    }

    unique_groups <- d[[as_name(grouping)]] |> unique() |> sort()

    split_d <- group_split(d, !!grouping) |> rev()
    for (g in split_d) {
      g.name <- unique(g[[as_name(grouping)]])
      g.level <- which(g.name == levels(g.name))
      lw <- seq.int(2,1,length.out = length(levels(g.name)))[g.level]
      g.name <- str_c(relates_to,", ",tolower(g.name))
      legend.rank <- p$legend_ranks[as_name(relates_to)] + (g.level*10)
      p <-
        p |>
        add_trace(data=g, y = ~value, text = g.name,
                  hovertemplate = ptt_plot_hovertemplate(hovertext),
                  line = list(width = lw),
                  legendgroup = relates_to,
                  legendrank = legend.rank,
                  showlegend = showlegend,
                  name = g.name,
                  color = I(p$color_vector[relates_to]), type = "scatter", mode ='lines'
        )
    }

    sec_d <- map_dfr(split_d, ~ .x) |>
      rename(csv.data.tiedot = !! rlang::sym(rlang::quo_name(grouping))) |>
      select(csv.data.tiedot, time, value) |>
      mutate(
        csv.data.tiedot = str_c(as_name(relates_to),", ",csv.data.tiedot),
        across(everything(), ~ as.character(.x)),
        value = str_replace(value, "\\.",",")
      )
    p$data <- bind_rows(p$data, sec_d) |> arrange(time, csv.data.tiedot)
    p |> ptt_plot_set_modebar(p$title, p$subtitle, p$png_attrs, T)
  }

#' @importFrom dplyr group_split
#' @importFrom purrr map
#' @importFrom plotly plot_ly add_trace layout subplot
#' @importFrom stringr str_replace_all
ptt_plot_get_facet_plot <- function(d, facet_split, height, grouping, plot_type, trace_color, highlight, color_vector, grid_color, hovertext, plot_mode, font_size, font_color, ticktypes, axis_limits) {

  split_facet <- d %>% group_split(!!facet_split)

  p <- map2(split_facet,seq(length(split_facet)), function(facet, i) {

    p <- plot_ly(facet, x = ~time, height = height)

    split_d <- group_split(facet, !!grouping)
    split_d <- if(any(plot_type == "scatter")) { rev(split_d) } else { split_d }

    for (g in split_d) {
      g.color <- unique(g[[as_name(grouping)]])
      g.name <- unique(g[[as_name(grouping)]])
      g.level <-  which(g.name == levels(g.name))
      g.type <- unique(g$plot.type)
      g.linewidth <- unique(g$line.width)
      legend.rank <- g.level * 100
      show.legend <- if (i > 1) {F} else if(!is.null(trace_color)) { T } else { ptt_plot_set_highlight(highlight, g) }
      trace.color <- I(color_vector[as.character(g.color)])
      if(is.na(trace.color)) {trace.color <- I(grid_color)}
      p <- p |>
        add_trace(data=g, y = ~value, text = g.name,
                  texttemplate = NA,
                  hovertemplate = ptt_plot_hovertemplate(hovertext),
                  line = if(g.type == "scatter") { list(width = g.linewidth) } else { NULL },
                  offsetgroup = if(g.type == "bar") { g.name } else { NULL },
                  legendgroup = g.name,
                  legendrank = legend.rank,
                  showlegend = show.legend,
                  name = g.name,
                  color = trace.color,
                  type = g.type, mode = if(g.type == "scatter") { "lines" } else { NULL }
        )
    }

    if(!plot_mode %in% c("dodge","stack","horizontal")) {
      stop("Plot mode must be \"dodge\", \"stack\" or \"horizontal\"!", call. = F)
    } else {
      p_mode <- str_replace_all(plot_mode, c("dodge|horizontal" = "group", "stack" = "relative"))
      p  <- layout(p, barmode = p_mode)
    }
    if(i > 1) {
      p <- p %>%
        ptt_plot_set_ticks(list(size = font_size, family = "sans-serif", color = font_color), ticktypes = ticktypes) %>%
        layout(yaxis = list(range = axis_limits$y, showticklabels = F, showline = T))
    }

    p

  })

  subplot(p)
}

#' @importFrom rlang sym
#' @importFrom dplyr mutate group_by ungroup
get_bar_widths <- function(df, width_col) {
  get_offset <- function(the_count) {
    seq(-0.45, length.out = the_count, by = 1/the_count)
  }
  df %>%
    add_count((!!sym(width_col)) , name = "bar_width") %>%
    group_by((!!sym(width_col)) ) %>%
    mutate(bar_offset = get_offset(max(bar_width)),
           bar_width = ifelse(row_number() == last(row_number()), 1/bar_width*0.9, 1/bar_width)) %>%
    ungroup()

}

#' @importFrom dplyr group_split
#' @importFrom plotly plot_ly add_trace layout subplot
#' @importFrom stringr str_replace_all str_trunc
#' @importFrom stats as.formula
ptt_plot_get_plot <- function(d, xaxis, yaxis, height, grouping, plot_type, trace_color, highlight, color_vector, grid_color, hovertext, plot_mode) {

  # print(plot_mode)
  if(plot_mode == "horizontal") {
    d <- get_bar_widths(d, yaxis)
    hovertemplate <- "%{text}<br>%{customdata} <br>%{x}<extra></extra>"
  } else {
    hovertemplate <- ptt_plot_hovertemplate(hovertext)

  }

  p <- plot_ly(d, x = as.formula(str_c("~",xaxis)), height = height)

  split_d <- group_split(d, !!grouping)
  split_d <- if(any(plot_type == "scatter")) { rev(split_d) } else { split_d }

  for (g in split_d) {
    g.text <- unique(g[[as_name(grouping)]])
    if(plot_mode == "horizontal") {
      g.fullname <- g[[names(plot_mode)]]
      g[[names(plot_mode)]] <- fct_relabel(g[[names(plot_mode)]], ~ str_trunc(.,40, ellipsis = ".."))
    } else { g.fullname <- NA}
    g.color <- unique(g[[as_name(grouping)]])
    g.name <- unique(g[[as_name(grouping)]])
    g.text <- unique(g[[as_name(grouping)]])
    g.level <-  which(g.name == levels(g.name))
    g.type <- unique(g$plot.type)
    g.linewidth <- unique(g$line.width)
    legend.rank <- g.level * 100
    show.legend <- if(!is.null(trace_color)) { T } else { ptt_plot_set_highlight(highlight, g) }
    trace.color <- I(color_vector[as.character(g.color)])
    if(is.na(trace.color)) {trace.color <- I(grid_color)}
    p <- p |>
      add_trace(data=g, y = as.formula(str_c("~",yaxis)),
                text = g.text,
                customdata = g.fullname,
                texttemplate = NA,
                hovertemplate = hovertemplate,
                line = if(g.type == "scatter") { list(width = g.linewidth) } else { NULL },
                offsetgroup = if(g.type == "bar") { g.name } else { NULL },
                legendgroup = g.name,
                legendrank = legend.rank,
                showlegend = show.legend,
                orientation = ifelse(plot_mode == "horizontal","h","v"),
                offset = if(plot_mode == "horizontal") { ~bar_offset } else { NULL },
                width = if(plot_mode == "horizontal") { ~bar_width } else { NULL },
                name = g.name,
                color = trace.color,
                type = g.type,
                mode = if(g.type == "scatter") { "lines" } else { NULL }
      )
  }

  if(!plot_mode %in% c("dodge","stack","horizontal")) {
    stop("Plot mode must be \"dodge\", \"stack\" or \"horizontal\"!", call. = F)
  } else {
    plot_mode <- str_replace_all(plot_mode, c("dodge|horizontal" = "group", "stack" = "relative"))
    p  <- layout(p, barmode = plot_mode)
  }

  p

}


#' @importFrom rlang as_name
#' @importFrom dplyr summarize filter pull
ptt_plot_get_color_vector <- function(trace_color, unique_groups, highlight, d, grouping) {
  if(!is.null(trace_color)) {

    if(!all(ptt_plot_are_colors(trace_color))) {
      stop("Trace colors must be 6-character hexadecimal colors or among strings provided by grDevices::colors!", call. = F)
    } else if (length(trace_color) == 1 & is.null(names(trace_color))){
      color_vector <- rep(trace_color, length(unique_groups)) %>% set_names(unique_groups)
    } else if (!all(unique_groups %in% names(trace_color)) & !(".other" %in% names(trace_color)) ) {
      stop(str_c("Either trace color must be a single color string, or all variables in column \"",as_name(grouping),"\" must have a corresponding trace color, or key \".other\" must be included, or trace_color must be NULL!"), call. = F)
    } else {
      ug <- as.character(unique_groups)
      missing_groups <- ug %>% subset(!. %in% names(trace_color))
      if(length(missing_groups) > 0) {
        detected_traces <- map2(unname(trace_color), names(trace_color), function(tc,nm) {
          miss <- missing_groups %>% subset(str_detect(., str_c(nm, collapse = "|")))
          rep(tc, length(miss)) %>% setNames(miss)
        }) %>% purrr::compact() %>% unlist()
        trace_color <- c(trace_color, detected_traces)
      }
      color_vector <- c(trace_color[ug[ug %in% names(trace_color)]],
                        ug[!ug %in% names(trace_color)] %>% length() %>% rep(trace_color[".other"], .) %>%
                          set_names(ug[!ug %in% names(trace_color)]))
    }
    if(!is.null(highlight)) {message("Highlight is ignored when providing trace colors.")}

  } else if(!is.null(highlight)) {
    if (is.double(highlight)) {
      un_groups <- d %>% group_by(!!grouping) %>% summarize(value = max(value, na.rm = T), .groups = "drop") %>% filter(value >= highlight) %>% pull(!!grouping)
    } else if (is.list(highlight)) {
      if (!all(c("value",".fun") %in% names(highlight))) {
        stop("Highlight must be NA, double, or a list with \"value\" and \".fun\"!\n Value limits what is shown in legend and given a color, .fun is the function used (default is max).")
      } else {
        un_groups <- d %>% group_by(!!grouping) %>% summarize(value = highlight$.fun(value, na.rm = T), .groups = "drop") %>% filter(value >= highlight$value) %>% pull(!!grouping)
      }
    } else {
      stop("Highlight must be NA, double, or a list with \"value\" and \".fun\"!\n Value limits what is shown in legend and given a color, .fun is the function used (default is max).")
    }
    un_groups <- unique_groups %>% subset(unique_groups %in% un_groups) |> droplevels()
    if(length(un_groups) == 0) { stop(str_c("No trace in \"",as_name(grouping),"\" fulfill the highlight requirements."), call. = F) }
    color_vector <- ptt_plot_set_colors(length(un_groups)) %>% set_names(un_groups)
    d[[as_name(grouping)]] <- fct_relevel(d[[as_name(grouping)]], levels(un_groups))
  } else {
    color_vector <- ptt_plot_set_colors(length(unique_groups)) |> set_names(unique_groups)
  }

  color_vector
}


#' @importFrom rlang sym quo_name
#' @importFrom tidyr unite
#' @importFrom dplyr select mutate across everything rename
#' @importFrom stringr str_replace
ptt_plot_transform_data_for_download <- function(d, grouping, facet_split, plot_mode) {
  d <- d |> rename(csv.data.tiedot = !! sym(quo_name(grouping)))
  if(!missing(facet_split)) { d <- unite(d, csv.data.tiedot, csv.data.tiedot, !!facet_split, sep = ", ")}
  if(plot_mode == "horizontal") { d <- unite(d, csv.data.tiedot, csv.data.tiedot, sym(quo_name(names(plot_mode))))}
  d |>
    select(csv.data.tiedot, time, value) |>
    mutate(
      across(everything(), ~ as.character(.x)),
      value = str_replace(value, "\\.",",")
    )
}
