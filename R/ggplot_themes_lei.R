#' Theme ggplot2: Universiteit Leiden (LEI)
#'
#' Plot theme for \pkg{ggplot2} with the colours based on the style guide (huisstijlrichtlijnen) of the Universiteit Leiden. Which can be found via the following link:https://huisstijl.universiteitleiden.nl
#'
#' @param txt main text colour of the plot (black)
#' @param lei main colour
#' @param lei_sub supporting colour for the main colour
#' @param lei_st alternative colour
#' @param lei_st_sub supporting colour for the alternative colour
#'
#' @returns returns ggplot2 with the Universiteit Leiden theme.
#' @export
#'
#' @importFrom ggplot2 ggplot
#' @importFrom ggplot2 theme
#' @importFrom ggplot2 theme_grey
#' @importFrom ggplot2 element_text
#' @importFrom ggplot2 margin
#' @importFrom ggplot2 element_blank
#'
#'
#' @examples
#' library(ggplot2)
#' data(mtcars)
#' ggplot(mtcars, aes(x = mpg, y = wt, color = factor(gear))) +
#'  geom_point() +
#'  labs(title = "Mileage vs. Weight", subtitle = "Grouped by Gear", caption = "Source: mtcars") +
#'  theme_lei()

theme_lei <- function(txt = "#000000", lei = "#001158", lei_sub = "#bcd2ff", lei_st = "#524f47", lei_st_sub = "#C9BEC0") {
  theme_grey() +
    theme(
      # title, subtitle and caption location in plot
      plot.title.position = "plot", # actually puts the title to the left of the plot (including the value of the y-axis)
      plot.caption.position = "plot", # actually puts the plot caption (source) to the left of the plot (including the value of the y-axis) and if plot.title.position = "plot" also the subtitle.
      plot.title = element_text(hjust = 0, face = "bold", colour = lei),
      plot.subtitle = element_text(hjust = 0, face = "bold", colour = lei_st),
      plot.caption = element_text(hjust = 0, margin = margin(t = 20), colour = txt), # Add top margin to caption
      # plot background
      #        panel.background = element_rect(fill = lei_st_sub),
      # x- and y-axis
      axis.title = element_blank(), # Remove x-axis and y-axis label
      #        geom_text(size = 3, position = position_stack(vjust = 0.5), color = "#d73027"),
      #        axis.ticks = element_blank(), # Remove x-axis and y-axis tick
      # Instituut <-  has its title on the outside (location where the y-label would be)
      strip.background = element_blank(),
      strip.text = element_text(color = txt, face = "bold"),
      strip.placement = "outside",
      legend.title = element_text(face = "bold", colour = lei)
    )
}









#' Theme ggplot2: MAPS Universiteit Leiden (LEI)
#'
#' Theme for ggplot2 if output is a map with the colours based on the style guide (huisstijlrichtlijnen) of the Universiteit Leiden. Which can be found via the following link:https://huisstijl.universiteitleiden.nl
#'
#'
#' @param txt main text colour of the plot (black)
#' @param lei main colour
#' @param lei_sub supporting colour for the main colour
#' @param lei_st alternative colour
#' @param primary alternative colour
#' @param secondary supporting colour for the alternative colour
#'
#' @returns ggplot2 map with the Universiteit Leiden map-theme.
#' @export
#'
#'
#' @importFrom ggplot2 ggplot
#' @importFrom ggplot2 theme
#' @importFrom ggplot2 theme_grey
#' @importFrom ggplot2 element_text
#' @importFrom ggplot2 margin
#' @importFrom ggplot2 element_blank
#'
#'
#' @examples
#' library(ggplot2)
#' library(maps)
#' plot_world_map <- function(txt = "#000000", lei = "#001158",
#'                             primary = "#FFFFFF", secondary = "#888888") {
#'   world_map <- map_data("world")
#'   ggplot() +
#'     geom_polygon(
#'       data = world_map,
#'       aes(x = long, y = lat, group = group),
#'       fill = secondary,
#'       color = primary
#'     ) +
#'     coord_fixed(1.3) +
#'     labs(
#'       title = "World Map",
#'       caption = "Source: R package 'maps'"
#'     ) +
#'     theme_lei_map(txt, lei, primary, secondary)
#' }
#'
#' plot_world_map()


theme_lei_map <- function(txt = "#000000", lei = "#001158", lei_sub = "#bcd2ff", lei_st = "#524f47", primary = "#FFFFFF", secondary = "#888888") {
  theme_grey() +
    theme(
      plot.caption = element_text(hjust = 0, margin = margin(t = 10), colour = txt), # Add top margin to caption
      plot.title = element_text(hjust = 0, face = "bold", colour = lei),
      plot.subtitle = element_text(hjust = 0, face = "bold", colour = lei_st),
      axis.title = element_blank(), # Remove x-axis and y-axis label
      axis.text = element_blank(), # Remove x-axis and y-axis text
      axis.ticks = element_blank() # Remove x-axis and y-axis tick
    )
}









#' Theme ggplot2: MAPS Universiteit Leiden (LEI) incl. legenda
#'
#' Theme for ggplot2 if output is a map with the colours based on the style guide (huisstijlrichtlijnen) of the Universiteit Leiden. Which can be found via the following link:https://huisstijl.universiteitleiden.nl
#'
#'
#' @param txt main text colour of the plot (black)
#' @param lei main colour
#' @param lei_sub supporting colour for the main colour
#' @param lei_st alternative colour
#' @param primary alternative colour
#' @param secondary supporting colour for the alternative colour
#'
#' @returns ggplot2 map with the Universiteit Leiden map-theme.
#' @export
#'
#'
#' @importFrom ggplot2 ggplot
#' @importFrom ggplot2 theme
#' @importFrom ggplot2 theme_grey
#' @importFrom ggplot2 element_text
#' @importFrom ggplot2 margin
#' @importFrom ggplot2 element_blank
#'
#'
#' @examples
#' library(ggplot2)
#' library(maps)
#' plot_world_map <- function(txt = "#000000", lei = "#001158",
#'                             primary = "#FFFFFF", secondary = "#888888") {
#'   world_map <- map_data("world")
#'   ggplot() +
#'     geom_polygon(
#'       data = world_map,
#'       aes(x = long, y = lat, group = group),
#'       fill = secondary,
#'       color = primary
#'     ) +
#'     coord_fixed(1.3) +
#'     labs(
#'       title = "World Map",
#'       caption = "Source: R package 'maps'"
#'     ) +
#'     theme_lei_map(txt, lei, primary, secondary)
#' }
#'
#' plot_world_map()


theme_lei_map_legend <- function(txt = "#000000", lei = "#001158", lei_sub = "#bcd2ff", lei_st = "#524f47", primary = "#FFFFFF", secondary = "#888888") {
  theme_grey() +
    theme(
      plot.caption = element_text(hjust = 0, margin = margin(t = 10), colour = txt), # Add top margin to caption
      plot.title = element_text(hjust = 0, face = "bold", colour = lei),
      plot.subtitle = element_text(hjust = 0, face = "bold", colour = lei_st),
      axis.title = element_blank(), # Remove x-axis and y-axis label
      axis.text = element_blank(), # Remove x-axis and y-axis text
      axis.ticks = element_blank(), # Remove x-axis and y-axis tick
      legend.title = element_text(face = "bold", colour = lei)
    )
}





#' Theme ggplot2: Heatmap Universiteit Leiden (LEI)
#'
#' Theme for ggplot2 with the colours based on the style guide (huisstijlrichtlijnen) of the Universiteit Leiden. Which can be found via the following link:https://huisstijl.universiteitleiden.nl
#'
#' @param txt main text colour of the plot (black)
#' @param lei main colour
#' @param lei_sub supporting colour for the main colour
#' @param lei_st alternative colour
#' @param lei_st_sub supporting colour for the alternative colour
#'
#' @returns returns ggplot2 with the Universiteit Leiden theme.
#' @export
#'
#' @importFrom ggplot2 ggplot
#' @importFrom ggplot2 theme
#' @importFrom ggplot2 theme_minimal
#' @importFrom ggplot2 element_text
#' @importFrom ggplot2 margin
#' @importFrom ggplot2 element_blank
#'
#'
#' @examples
#' library(ggplot2)
#' data(mtcars)
#' ggplot(mtcars, aes(x = mpg, y = wt, color = factor(gear))) +
#'  geom_point() +
#'  labs(title = "Mileage vs. Weight", subtitle = "Grouped by Gear", caption = "Source: mtcars") +
#'  theme_lei_heatmap()

theme_lei_heatmap <- function(txt = "#000000", lei = "#001158", lei_sub = "#bcd2ff", lei_st = "#524f47", lei_st_sub = "#C9BEC0") {
  theme_minimal() +
    theme(
      # title, subtitle and caption location in plot
      plot.title.position = "plot", # actually puts the title to the left of the plot (including the value of the y-axis)
      plot.caption.position = "plot", # actually puts the plot caption (source) to the left of the plot (including the value of the y-axis) and if plot.title.position = "plot" also the subtitle.
      plot.title = element_text(hjust = 0, face = "bold", colour = lei),
      plot.subtitle = element_text(hjust = 0, colour = lei_st),
      plot.caption = element_text(hjust = 0, margin = margin(t = 20), colour = txt), # Add top margin to caption
      # plot background
      #        panel.background = element_rect(fill = lei_st_sub),
      # x- and y-axis
      axis.title = element_blank(), # Remove x-axis and y-axis label
      #        geom_text(size = 3, position = position_stack(vjust = 0.5), color = "#d73027"),
      #        axis.ticks = element_blank(), # Remove x-axis and y-axis tick
      # Instituut <-  has its title on the outside (location where the y-label would be)
      strip.background = element_blank(),
      strip.text = element_text(color = txt, face = "bold"),
      strip.placement = "outside",
      legend.title = element_text(face = "bold", colour = lei)
    )
}















#' Theme ggplot2: Universiteit Leiden (LEI) Rechtsgeleerdheid
#'
#' Universiteit Leiden (main) Rechtsgeleerdheid (sub) theme for ggplot2 with the colours based on the style guide (huisstijlrichtlijnen) of the Universiteit Leiden. Which can be found via the following link:https://huisstijl.universiteitleiden.nl
#'
#' @param txt main text colour of the plot (black)
#' @param lei main colour
#' @param lei_st supporting colour for the main colour
#' @param lei_sub alternative colour
#' @param lei_st_sub supporting colour for the alternative colour
#' @param fdr main colour faculty
#' @param fdr_sub supporting colour for the main colour faculty
#'
#' @returns returns ggplot2 with the Universiteit Leiden FDR theme.
#' @export
#'
#'
#' @importFrom ggplot2 ggplot
#' @importFrom ggplot2 theme
#' @importFrom ggplot2 theme_grey
#' @importFrom ggplot2 element_text
#' @importFrom ggplot2 margin
#' @importFrom ggplot2 element_blank
#'
#'
#' @examples
#' library(ggplot2)
#' data(mtcars)
#' ggplot(mtcars, aes(x = mpg, y = wt, color = factor(gear))) +
#'  geom_point() +
#'  labs(title = "Mileage vs. Weight", subtitle = "Grouped by Gear", caption = "Source: mtcars") +
#'  theme_lei_fdr()

theme_lei_fdr <- function(txt = "#000000", lei = "#001158", lei_sub = "#bcd2ff", lei_st = "#524f47", lei_st_sub = "#C9BEC0", fdr = "#A41467", fdr_sub = "#F7C8D7") {
  theme_grey() +
    theme(
      # title, subtitle and caption location in plot
      plot.title.position = "plot", # actually puts the title to the left of the plot (including the value of the y-axis)
      plot.caption.position = "plot", # actually puts the plot caption (source) to the left of the plot (including the value of the y-axis) and if plot.title.position = "plot" also the subtitle.
      plot.title = element_text(hjust = 0, face = "bold", colour = lei),
      plot.subtitle = element_text(hjust = 0, face = "bold", colour = fdr),
      plot.caption = element_text(hjust = 0, margin = margin(t = 20), colour = txt), # Add top margin to caption
      # plot background
      #        panel.background = element_rect(fill = lei_st_sub),
      # x- and y-axis
      axis.title = element_blank(), # Remove x-axis and y-axis label
      #        axis.ticks = element_blank(), # Remove x-axis and y-axis tick
      #        geom_text(size = 3, position = position_stack(vjust = 0.5), color = "#d73027"),
      # Instituut <-  has its title on the outside (location where the y-label would be)
      strip.background = element_blank(),
      strip.text = element_text(color = txt, face = "bold"),
      strip.placement = "outside",
      legend.title = element_text(face = "bold", colour = lei)
    )
}





#' Theme ggplot2: Universiteit Leiden (LEI) Rechtsgeleerdheid
#'
#' Universiteit Leiden (main) Rechtsgeleerdheid (sub) theme for ggplot2 with the colours based on the style guide (huisstijlrichtlijnen) of the Universiteit Leiden. Which can be found via the following link:https://huisstijl.universiteitleiden.nl
#'
#' @param txt main text colour of the plot (black)
#' @param lei main colour
#' @param lei_st supporting colour for the main colour
#' @param lei_sub alternative colour
#' @param lei_st_sub supporting colour for the alternative colour
#' @param fdr main colour faculty
#' @param fdr_sub supporting colour for the main colour faculty
#'
#' @returns returns ggplot2 with the Universiteit Leiden FDR theme.
#' @export
#'
#'
#' @importFrom ggplot2 ggplot
#' @importFrom ggplot2 theme
#' @importFrom ggplot2 theme_grey
#' @importFrom ggplot2 element_text
#' @importFrom ggplot2 margin
#' @importFrom ggplot2 element_blank
#'
#'
#' @examples
#' library(ggplot2)
#' data(mtcars)
#' ggplot(mtcars, aes(x = mpg, y = wt, color = factor(gear))) +
#'  geom_point() +
#'  labs(title = "Mileage vs. Weight", subtitle = "Grouped by Gear", caption = "Source: mtcars") +
#'  theme_lei_fdr_heatmap()

theme_lei_fdr_heatmap <- function(txt = "#000000", lei = "#001158", lei_sub = "#bcd2ff", lei_st = "#524f47", lei_st_sub = "#C9BEC0", fdr = "#A41467", fdr_sub = "#F7C8D7") {
  theme_grey() +
    theme(
      # title, subtitle and caption location in plot
      plot.title.position = "plot", # actually puts the title to the left of the plot (including the value of the y-axis)
      plot.caption.position = "plot", # actually puts the plot caption (source) to the left of the plot (including the value of the y-axis) and if plot.title.position = "plot" also the subtitle.
      plot.title = element_text(hjust = 0, face = "bold", colour = lei),
      plot.subtitle = element_text(hjust = 0, face = "bold", colour = fdr),
      plot.caption = element_text(hjust = 0, margin = margin(t = 20), colour = txt), # Add top margin to caption
      # plot background
      #        panel.background = element_rect(fill = lei_st_sub),
      # x- and y-axis
      axis.title = element_blank(), # Remove x-axis and y-axis label
      #        axis.ticks = element_blank(), # Remove x-axis and y-axis tick
      #        geom_text(size = 3, position = position_stack(vjust = 0.5), color = "#d73027"),
      # Instituut <-  has its title on the outside (location where the y-label would be)
      strip.background = element_blank(),
      strip.text = element_text(color = txt, face = "bold"),
      strip.placement = "outside",
      legend.title = element_text(face = "bold", colour = lei)
    )
}





#' Theme ggplot2: Universiteit Leiden (LEI) Archeologie
#'
#' Universiteit Leiden (main) archeologie (sub) theme for ggplot2 with the colours based on the style guide (huisstijlrichtlijnen) of the Universiteit Leiden. Which can be found via the following link:https://huisstijl.universiteitleiden.nl
#'
#' @param txt main text colour of the plot (black)
#' @param lei main colour
#' @param lei_st supporting colour for the main colour
#' @param lei_sub alternative colour
#' @param lei_st_sub supporting colour for the alternative colour
#' @param fda main colour faculty
#' @param fda_sub supporting colour for the main colour faculty
#'
#' @returns returns ggplot2 with the Universiteit Leiden FDA theme.
#' @export
#'
#'
#' @importFrom ggplot2 ggplot
#' @importFrom ggplot2 theme
#' @importFrom ggplot2 theme_grey
#' @importFrom ggplot2 element_text
#' @importFrom ggplot2 margin
#' @importFrom ggplot2 element_blank
#'
#'
#' @examples
#' library(ggplot2)
#' data(mtcars)
#' ggplot(mtcars, aes(x = mpg, y = wt, color = factor(gear))) +
#'  geom_point() +
#'  labs(title = "Mileage vs. Weight", subtitle = "Grouped by Gear", caption = "Source: mtcars") +
#'  theme_lei_fda()

theme_lei_fda <- function(txt = "#000000", lei = "#001158", lei_sub = "#bcd2ff", lei_st = "#524f47", lei_st_sub = "#C9BEC0", fda = "#00653F", fda_sub ="#C0E1CC") {
  theme_grey() +
    theme(
      # title, subtitle and caption location in plot
      plot.title.position = "plot", # actually puts the title to the left of the plot (including the value of the y-axis)
      plot.caption.position = "plot", # actually puts the plot caption (source) to the left of the plot (including the value of the y-axis) and if plot.title.position = "plot" also the subtitle.
      plot.title = element_text(hjust = 0, face = "bold", colour = lei),
      plot.subtitle = element_text(hjust = 0, face = "bold", colour = fda),
      plot.caption = element_text(hjust = 0, margin = margin(t = 20), colour = txt), # Add top margin to caption
      # plot background
      #        panel.background = element_rect(fill = lei_st_sub),
      # x- and y-axis
      axis.title = element_blank(), # Remove x-axis and y-axis label
      #        axis.ticks = element_blank(), # Remove x-axis and y-axis tick
      #        geom_text(size = 3, position = position_stack(vjust = 0.5), color = "#d73027"),
      # Instituut <-  has its title on the outside (location where the y-label would be)
      strip.background = element_blank(),
      strip.text = element_text(color = txt, face = "bold"),
      strip.placement = "outside",
      legend.title = element_text(face = "bold", colour = lei)
    )
}





#' Theme ggplot2: Universiteit Leiden (LEI) Archeologie
#'
#' Universiteit Leiden (main) archeologie (sub) theme for ggplot2 with the colours based on the style guide (huisstijlrichtlijnen) of the Universiteit Leiden. Which can be found via the following link:https://huisstijl.universiteitleiden.nl
#'
#' @param txt main text colour of the plot (black)
#' @param lei main colour
#' @param lei_st supporting colour for the main colour
#' @param lei_sub alternative colour
#' @param lei_st_sub supporting colour for the alternative colour
#' @param fda main colour faculty
#' @param fda_sub supporting colour for the main colour faculty
#'
#' @returns returns ggplot2 with the Universiteit Leiden FDA theme.
#' @export
#'
#'
#' @importFrom ggplot2 ggplot
#' @importFrom ggplot2 theme
#' @importFrom ggplot2 theme_grey
#' @importFrom ggplot2 element_text
#' @importFrom ggplot2 margin
#' @importFrom ggplot2 element_blank
#'
#'
#' @examples
#' library(ggplot2)
#' data(mtcars)
#' ggplot(mtcars, aes(x = mpg, y = wt, color = factor(gear))) +
#'  geom_point() +
#'  labs(title = "Mileage vs. Weight", subtitle = "Grouped by Gear", caption = "Source: mtcars") +
#'  theme_lei_fda_heatmap()

theme_lei_fda_heatmap <- function(txt = "#000000", lei = "#001158", lei_sub = "#bcd2ff", lei_st = "#524f47", lei_st_sub = "#C9BEC0", fda = "#00653F", fda_sub ="#C0E1CC") {
  theme_grey() +
    theme(
      # title, subtitle and caption location in plot
      plot.title.position = "plot", # actually puts the title to the left of the plot (including the value of the y-axis)
      plot.caption.position = "plot", # actually puts the plot caption (source) to the left of the plot (including the value of the y-axis) and if plot.title.position = "plot" also the subtitle.
      plot.title = element_text(hjust = 0, face = "bold", colour = lei),
      plot.subtitle = element_text(hjust = 0, face = "bold", colour = fda),
      plot.caption = element_text(hjust = 0, margin = margin(t = 20), colour = txt), # Add top margin to caption
      # plot background
      #        panel.background = element_rect(fill = lei_st_sub),
      # x- and y-axis
      axis.title = element_blank(), # Remove x-axis and y-axis label
      #        axis.ticks = element_blank(), # Remove x-axis and y-axis tick
      #        geom_text(size = 3, position = position_stack(vjust = 0.5), color = "#d73027"),
      # Instituut <-  has its title on the outside (location where the y-label would be)
      strip.background = element_blank(),
      strip.text = element_text(color = txt, face = "bold"),
      strip.placement = "outside",
      legend.title = element_text(face = "bold", colour = lei)
    )
}





#' Theme ggplot2: LEI Geesteswetenschappen
#'
#' LEI Geesteswetenschappen theme for ggplot2 with the colours based on the style guide (huisstijlrichtlijnen) of the Universiteit Leiden. Which can be found via the following link:https://huisstijl.universiteitleiden.nl
#'
#' @param txt main text colour of the plot (black)
#' @param lei main colour
#' @param lei_st supporting colour for the main colour
#' @param lei_sub alternative colour
#' @param lei_st_sub supporting colour for the alternative colour
#' @param fgw main colour faculty
#' @param fgw_sub supporting colour for the main colour faculty
#'
#' @returns returns ggplot2 with the Universiteit Leiden FGW theme.
#' @export
#'
#'
#' @importFrom ggplot2 ggplot
#' @importFrom ggplot2 theme
#' @importFrom ggplot2 theme_grey
#' @importFrom ggplot2 element_text
#' @importFrom ggplot2 margin
#' @importFrom ggplot2 element_blank
#'
#'
#' @examples
#' library(ggplot2)
#' data(mtcars)
#' ggplot(mtcars, aes(x = mpg, y = wt, color = factor(gear))) +
#'  geom_point() +
#'  labs(title = "Mileage vs. Weight", subtitle = "Grouped by Gear", caption = "Source: mtcars") +
#'  theme_lei_fgw()

theme_lei_fgw <- function(txt = "#000000", lei = "#001158", lei_sub = "#bcd2ff", lei_st = "#524f47", lei_st_sub = "#C9BEC0", fgw = "#4D781F", fgw_sub ="#E2F6CB")  {
  theme_grey() +
    theme(
      # title, subtitle and caption location in plot
      plot.title.position = "plot", # actually puts the title to the left of the plot (including the value of the y-axis)
      plot.caption.position = "plot", # actually puts the plot caption (source) to the left of the plot (including the value of the y-axis) and if plot.title.position = "plot" also the subtitle.
      plot.title = element_text(hjust = 0, face = "bold", colour = lei),
      plot.subtitle = element_text(hjust = 0, face = "bold", colour = fgw),
      plot.caption = element_text(hjust = 0, margin = margin(t = 20), colour = txt), # Add top margin to caption
      # plot background
      #        panel.background = element_rect(fill = lei_st_sub),
      # x- and y-axis
      axis.title = element_blank(), # Remove x-axis and y-axis label
      #        axis.ticks = element_blank(), # Remove x-axis and y-axis tick
      #        geom_text(size = 3, position = position_stack(vjust = 0.5), color = "#d73027"),
      # Instituut <-  has its title on the outside (location where the y-label would be)
      strip.background = element_blank(),
      strip.text = element_text(color = txt, face = "bold"),
      strip.placement = "outside",
      legend.title = element_text(face = "bold", colour = lei)
    )
}





#' Theme ggplot2: LEI Geesteswetenschappen
#'
#' LEI Geesteswetenschappen theme for ggplot2 with the colours based on the style guide (huisstijlrichtlijnen) of the Universiteit Leiden. Which can be found via the following link:https://huisstijl.universiteitleiden.nl
#'
#' @param txt main text colour of the plot (black)
#' @param lei main colour
#' @param lei_st supporting colour for the main colour
#' @param lei_sub alternative colour
#' @param lei_st_sub supporting colour for the alternative colour
#' @param fgw main colour faculty
#' @param fgw_sub supporting colour for the main colour faculty
#'
#' @returns returns ggplot2 with the Universiteit Leiden FGW theme.
#' @export
#'
#'
#' @importFrom ggplot2 ggplot
#' @importFrom ggplot2 theme
#' @importFrom ggplot2 theme_grey
#' @importFrom ggplot2 element_text
#' @importFrom ggplot2 margin
#' @importFrom ggplot2 element_blank
#'
#'
#' @examples
#' library(ggplot2)
#' data(mtcars)
#' ggplot(mtcars, aes(x = mpg, y = wt, color = factor(gear))) +
#'  geom_point() +
#'  labs(title = "Mileage vs. Weight", subtitle = "Grouped by Gear", caption = "Source: mtcars") +
#'  theme_lei_fgw_heatmap()

theme_lei_fgw_heatmap <- function(txt = "#000000", lei = "#001158", lei_sub = "#bcd2ff", lei_st = "#524f47", lei_st_sub = "#C9BEC0", fgw = "#4D781F", fgw_sub ="#E2F6CB")  {
  theme_grey() +
    theme(
      # title, subtitle and caption location in plot
      plot.title.position = "plot", # actually puts the title to the left of the plot (including the value of the y-axis)
      plot.caption.position = "plot", # actually puts the plot caption (source) to the left of the plot (including the value of the y-axis) and if plot.title.position = "plot" also the subtitle.
      plot.title = element_text(hjust = 0, face = "bold", colour = lei),
      plot.subtitle = element_text(hjust = 0, face = "bold", colour = fgw),
      plot.caption = element_text(hjust = 0, margin = margin(t = 20), colour = txt), # Add top margin to caption
      # plot background
      #        panel.background = element_rect(fill = lei_st_sub),
      # x- and y-axis
      axis.title = element_blank(), # Remove x-axis and y-axis label
      #        axis.ticks = element_blank(), # Remove x-axis and y-axis tick
      #        geom_text(size = 3, position = position_stack(vjust = 0.5), color = "#d73027"),
      # Instituut <-  has its title on the outside (location where the y-label would be)
      strip.background = element_blank(),
      strip.text = element_text(color = txt, face = "bold"),
      strip.placement = "outside",
      legend.title = element_text(face = "bold", colour = lei)
    )
}





#' Theme ggplot2: Universiteit Leiden (LEI) Wiskunde en Natuurwetenschappen
#'
#' Universiteit Leiden (main) Wiskunde en Natuurwetenschappen (sub) theme for ggplot2 with the colours based on the style guide (huisstijlrichtlijnen) of the Universiteit Leiden. Which can be found via the following link:https://huisstijl.universiteitleiden.nl
#'
#' @param txt main text colour of the plot (black)
#' @param lei main colour
#' @param lei_st supporting colour for the main colour
#' @param lei_sub alternative colour
#' @param lei_st_sub supporting colour for the alternative colour
#' @param fwn main colour faculty
#' @param fwn_sub supporting colour for the main colour faculty
#'
#' @returns returns ggplot2 with the Universiteit Leiden FWN theme.
#' @export
#'
#'
#' @importFrom ggplot2 ggplot
#' @importFrom ggplot2 theme
#' @importFrom ggplot2 theme_grey
#' @importFrom ggplot2 element_text
#' @importFrom ggplot2 margin
#' @importFrom ggplot2 element_blank
#'
#'
#' @examples
#' library(ggplot2)
#' data(mtcars)
#' ggplot(mtcars, aes(x = mpg, y = wt, color = factor(gear))) +
#'  geom_point() +
#'  labs(title = "Mileage vs. Weight", subtitle = "Grouped by Gear", caption = "Source: mtcars") +
#'  theme_lei_fwn()

theme_lei_fwn <- function(txt = "#000000", lei = "#001158", lei_sub = "#bcd2ff", lei_st = "#524f47", lei_st_sub = "#C9BEC0", fwn = "#BE4500", fwn_sub ="#FFF0D7")  {
  theme_grey() +
    theme(
      # title, subtitle and caption location in plot
      plot.title.position = "plot", # actually puts the title to the left of the plot (including the value of the y-axis)
      plot.caption.position = "plot", # actually puts the plot caption (source) to the left of the plot (including the value of the y-axis) and if plot.title.position = "plot" also the subtitle.
      plot.title = element_text(hjust = 0, face = "bold", colour = lei),
      plot.subtitle = element_text(hjust = 0, face = "bold", colour = fwn),
      plot.caption = element_text(hjust = 0, margin = margin(t = 20), colour = txt), # Add top margin to caption
      # plot background
      #        panel.background = element_rect(fill = lei_st_sub),
      # x- and y-axis
      axis.title = element_blank(), # Remove x-axis and y-axis label
      #        axis.ticks = element_blank(), # Remove x-axis and y-axis tick
      #        geom_text(size = 3, position = position_stack(vjust = 0.5), color = "#d73027"),
      # Instituut <-  has its title on the outside (location where the y-label would be)
      strip.background = element_blank(),
      strip.text = element_text(color = txt, face = "bold"),
      strip.placement = "outside",
      legend.title = element_text(face = "bold", colour = lei)
    )
}





#' Theme ggplot2: Universiteit Leiden (LEI) Wiskunde en Natuurwetenschappen
#'
#' Universiteit Leiden (main) Wiskunde en Natuurwetenschappen (sub) theme for ggplot2 with the colours based on the style guide (huisstijlrichtlijnen) of the Universiteit Leiden. Which can be found via the following link:https://huisstijl.universiteitleiden.nl
#'
#' @param txt main text colour of the plot (black)
#' @param lei main colour
#' @param lei_st supporting colour for the main colour
#' @param lei_sub alternative colour
#' @param lei_st_sub supporting colour for the alternative colour
#' @param fwn main colour faculty
#' @param fwn_sub supporting colour for the main colour faculty
#'
#' @returns returns ggplot2 with the Universiteit Leiden FWN theme.
#' @export
#'
#'
#' @importFrom ggplot2 ggplot
#' @importFrom ggplot2 theme
#' @importFrom ggplot2 theme_grey
#' @importFrom ggplot2 element_text
#' @importFrom ggplot2 margin
#' @importFrom ggplot2 element_blank
#'
#'
#' @examples
#' library(ggplot2)
#' data(mtcars)
#' ggplot(mtcars, aes(x = mpg, y = wt, color = factor(gear))) +
#'  geom_point() +
#'  labs(title = "Mileage vs. Weight", subtitle = "Grouped by Gear", caption = "Source: mtcars") +
#'  theme_lei_fwn_heatmap()

theme_lei_fwn_heatmap <- function(txt = "#000000", lei = "#001158", lei_sub = "#bcd2ff", lei_st = "#524f47", lei_st_sub = "#C9BEC0", fwn = "#BE4500", fwn_sub ="#FFF0D7")  {
  theme_minimal() +
    theme(
      # title, subtitle and caption location in plot
      plot.title.position = "plot", # actually puts the title to the left of the plot (including the value of the y-axis)
      plot.caption.position = "plot", # actually puts the plot caption (source) to the left of the plot (including the value of the y-axis) and if plot.title.position = "plot" also the subtitle.
      plot.title = element_text(hjust = 0, face = "bold", colour = lei),
      plot.subtitle = element_text(hjust = 0, face = "bold", colour = fwn),
      plot.caption = element_text(hjust = 0, margin = margin(t = 20), colour = txt), # Add top margin to caption
      # plot background
      #        panel.background = element_rect(fill = lei_st_sub),
      # x- and y-axis
      axis.title = element_blank(), # Remove x-axis and y-axis label
      #        axis.ticks = element_blank(), # Remove x-axis and y-axis tick
      #        geom_text(size = 3, position = position_stack(vjust = 0.5), color = "#d73027"),
      # Instituut <-  has its title on the outside (location where the y-label would be)
      strip.background = element_blank(),
      strip.text = element_text(color = txt, face = "bold"),
      strip.placement = "outside",
      legend.title = element_text(face = "bold", colour = lei)
    )
}
