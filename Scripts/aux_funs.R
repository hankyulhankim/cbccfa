
# ggplot Theme ------------------------------------------------------------
# The colour theme used in this manuscript
# It is not associated with any official WARN-D colors - the name is just 
# used for convenience
theme_warnd <- function() {
  # add google font
  sysfonts::font_add_google("News Cycle", "news")
  # use showtext
  showtext::showtext_auto()
  # theme
  ggplot2::theme_minimal(base_family = "news") +
    ggplot2::theme(
      # remove minor grid
      panel.grid.minor = ggplot2::element_blank(),
      # Title and Axis Texts
      plot.title = ggplot2::element_text(face = "bold", size = ggplot2::rel(1.2), hjust = 0.5),
      plot.subtitle = ggplot2::element_text(size = ggplot2::rel(1.1), hjust = 0.5),
      axis.title = ggplot2::element_text(size = ggplot2::rel(1.1)),
      axis.text = ggplot2::element_text(size = ggplot2::rel(1)),
      axis.text.x = ggplot2::element_text(margin = ggplot2::margin(5, b = 10)),
      
      # Faceting
      strip.text = ggplot2::element_text(face = "plain", size = ggplot2::rel(1.1), hjust = 0.5),
      strip.background = ggplot2::element_rect(fill = NA, color = NA),
      # Grid
      panel.grid = ggplot2::element_line(colour = "#F3F4F5"),
      # Legend
      legend.title = ggplot2::element_text(face = "bold"),
      legend.position = "top",
      legend.justification = 1,
      # Panel/Facets
      panel.spacing.y = ggplot2::unit(1.5, "lines")
    )
}




# Raincloud plot ----------------------------------------------------------
# This function creates a raincloud plot, which is a combination of a boxplot and a density plot.
# The function takes one argument, fillvar, which represents the variable used to fill the raincloud plot. 
# By default, it is set to the value of the item variable.
# This function, geom_raincloud, is used to create a raincloud plot, which combines a half-eye plot, 
# jittered points, and a boxplot. 

geom_raincloud <- function(fillvar = item,
                           ...){      # args to geom_boxplot
  list(
    # add a half-eye plot using ggdist package
    ggdist::stat_halfeye(point_colour = NA,
                         adjust = .5,
                         width = .6,
                         .width = 0,            
                         justification = -.2) ,
    # add jittered points with low alpha to reduce overplotting
    # add jittering for the same purpose
    ggplot2::geom_point(size = 1,
                        alpha = 0.15,
                        position = ggplot2::position_jitter(seed = 2022, width = .05)
    ),
    # add a boxplot with fill color based on fillvar and lightened by 75%
    ggplot2::geom_boxplot(aes(
                          fill = {{fillvar}},
                          # the lightening makes the inner color of the boxplot
                          # lighter
                          fill = after_scale(colorspace::lighten(fill, .75))
                          ),
                          # some visual arguments to make the boxplot
                          # appear lighter
                          width = .15, 
                          alpha = .5, 
                          lwd = 1, 
                          fatten = 1.5,
                          outlier.shape = NA,
                          size = 1.15,
                          ...
    ),
    # apply a custom theme
    theme_warnd(),
    # set y-axis scale and labels
    ggplot2::scale_y_continuous(limits = c(1,7), breaks = 1:7, labels = 1:7,),
    # remove axis labels
    ggplot2::labs(x = "",
                  y = ""),
    # remove legend
    ggplot2::theme(legend.position="none")
  )
}



# Likert activity plot ----------------------------------------------------
# The gg_likact function creates a stacked bar plot to visualize the distribution of activities 
# based on a specified variable, using a diverging color palette.

gg_likact <- function(fillvar = item){
  act_cat <-  c("Social", "Physical", "Active Leisure", "Passive Leisure",
        "Study/Work", "Chores", "On way", "Eating", "Other", "Nothing")
  # color palette to use
  palette <- colorspace::diverging_hcl(7, palette = "Blue-Red 2")
 list( 
  # Create a stacked bar plot with reversed position and specified width
  geom_bar(width = 0.8, position = position_fill(reverse = TRUE)),
  # Set y-axis label
  labs(y = ""),
  # Apply custom theme
  theme_warnd(),
  # Remove legend and adjust plot margins
  theme(legend.position="none",
    plot.margin = unit(rep(1,4), "cm")),
  # Apply diverging color palette to fill
  colorspace::scale_fill_discrete_diverging(palette = "Blue-Red 2"),
  # Set x-axis limits and labels
  scale_x_continuous(expand = c(0, 0), labels = paste0(seq(0, 100, 25), "%")),
  # Prevent clipping of plot elements
  coord_cartesian(clip = "off"),
  # Annotate the scale with text labels
  # Position is hard-coded for now, as this is quite finicky
  annotate("text",
       label = "Not at all",
       x = 0.088,
       y = 10.90,
       family = "news",
       col = palette[1],
       size = 4.8) ,
  annotate("text",
       label = "Very much",
       x = 0.893,
       y = 10.90,
       family = "news",
       col = palette[7],
       size = 4.8))
}


# Prepare data for activity plot ------------------------------------------
# This function prepares data for the activity plot
# which is then created by gg_likact

prep_likact <- function(data,
                        var,
                        item_col = item,
                        answer_col = answer_id,
                        id_col = user_id,
                        count_col = counter,
                        act_labels = act_cat){
  
  # convert the variable name to a string
  var_enq <- deparse(substitute(var))

  # filter data based on the specified variable and "activity" column
  data %>% 
    filter({{item_col}} == var_enq | {{item_col}} == "activity") %>% 
    # group by user_id and item
    group_by({{id_col}}, {{item_col}}) %>% 
    # arrange by counter within each group (correct order of time series)
    arrange({{count_col}}, .by_group = TRUE) %>% 
    # eep only the first occurrence of each counter within each group
    distinct({{count_col}}, .keep_all = TRUE) %>% 
    # remove grouping
    ungroup() %>% 
    # pivot the data wider, with item and answer_id as columns
    pivot_wider(names_from = {{item_col}}, values_from = {{answer_col}}, values_fn = mean) %>% 
    # Convert "activity" column to a factor with specified labels
    mutate(activity = factor(activity, labels = {{act_labels}})) %>% 
    # reorder "activity" factor based on the frequency of the levels
    mutate(activity = reorder(activity, activity, FUN = length, decreasing = FALSE)) %>% 
    # Filter out any rows with missing activity
    filter(!is.na(activity))
}



# Create activity plot ----------------------------------------------------
# Create activity plot for given item. Makes it easy to create plots for 
# multiple items

# Function to create an activity plot for a specific item
create_likact <- function(df, 
                          item_name,
                          save = TRUE){

  var_enq <- deparse(substitute(item_name))
  
  # Filter the data based on the specified item and "activity" column
  plot_act <- data %>%
    filter(item == var_enq  | item == "activity") %>%
    # Group the data by user_id and item
    group_by(user_id, item) %>%
    # Arrange the data by counter within each group
    arrange(counter, .by_group = TRUE) %>%
    # Keep only the first occurrence of each counter within each group
    distinct(counter, .keep_all = TRUE) %>%
    # Ungroup the data
    ungroup() %>%
    # Pivot the data wider, with item and answer_id as columns
    pivot_wider(names_from = item, values_from = answer_id, values_fn = mean) %>%
    # Convert the "activity" column to a factor with specified labels
    mutate(activity = factor(activity, labels = act_cat)) %>%
    # Reorder the levels of the "activity" factor based on their frequency
    mutate(activity = reorder(activity, activity, FUN = length, decreasing = FALSE)) %>%
    # Filter out any rows with missing values in the "activity" column
    filter(!is.na(activity)) %>%
    # Create a ggplot object with specified aesthetics and layers
    ggplot(aes(y = activity, fill = as.factor({{item_name}})))+
    gg_likact({{item_name}})+
    labs(x = var_enq)

  if(isTRUE(save)){
    # Save the plot as an SVG file
    ggsave(filename = paste0("plot_", var_enq, "_act12.svg"),
           device = "svg", path = here("figures/"),
           width = 14, height = 10, units = c("cm"))
  }
  
}



# Density estimation ------------------------------------------------------
# Directly based on: https://github.com/jmbh/ModalitySkewnessPaper/blob/main/EstimateModalitySkew.R
# slightly adjusted for our needs
# See the original paper for more details on how density is estimated here
# takes data vector x as input
DensMMdet <- function(X,
                      adjust = 3,
                      noise = 0.4,
                      n = 100,
                      plot = FALSE) {
  # add some normal noise
  Xn <- X + rnorm(length(X), 0, noise)
  # density estimation
  den <- density(Xn,
                 bw = "SJ",
                 adjust = adjust,
                 n = n)
  if (plot)
    plot(den)
  # Compute number of reversals
  ni <- length(den$y)
  # difference between consecutive density values
  diff <- den$y[-ni] - den$y[-1]
  # check for sign reversal
  sign_reversals <- sign(diff[-(ni - 1)]) != sign(diff[-1])
  Nrev <- sum(sign_reversals)
  # compute modality basaed on sign reversals
  Modality <- ceiling(Nrev / 2)
  # prepare output
  outlist <- list("M" = Modality,
                  "den_x" = den$x,
                  "den_y" = den$y)
  
  return(outlist)
  
}

# Function for estimating density and detecting modality 
# for specified variables in a dataset
# It filters out unsuitable data
# then performs density estimation multiple time to reduce noise 
# also computes skewness
# stores most frequent modality + corresponding density estimate
# for each user
est_density <- function(data, vars, n = 100, ...){
  # General inputs
  id <- unique(data$user_id)
  n_id <- length(id)
  var_set <- vars
  n_vars <- length(var_set)
  
  # store results
  a_density <- array(NA, dim = c(n_id, n_vars, 2, n))
  m_BC <- m_skew <- m_qntl <- matrix(NA, n_id, n_vars)
  
  # store exclusion criteria
  # not relevant for our purose here
  m_excl <- matrix(0, n_vars, 4) # 7 datasets, 3 reasons for exclusions + total count
  
  for(i in 1:n_id){
    for(j in 1:n_vars){
      
      # Get single time series
      # adapt to dataframe/tibble formating
      data_i_j <- as.double(unlist(data[data$user_id == id[i], var_set[j]]))
      data_i_j <- na.omit(data_i_j)
      range_i_j <- max(data_i_j) - min(data_i_j)
      
      # Exclusion criteria
      excl_ind <- 0
      
      if(length(data_i_j) == 0) {       # exclude if no data
        m_excl[j, 1] <- m_excl[j, 1] + 1
        excl_ind <- 1
      } else {
        if(sd(data_i_j) < 0.01) {   # exclude if small variance
          m_excl[j, 2] <- m_excl[j, 2] + 1
          excl_ind <- 1
        }
        # exclde cases where range = 1
        # adding noise would create multi-modality
        if(range_i_j == 1) { 
          m_excl[j, 3] <- m_excl[j, 3] + 1
          excl_ind <- 1
        }
      } 
      m_excl[j, 4] <- m_excl[j, 4] + excl_ind # to get total count (some of the exclusion criteria may be dependent)
      
      # --- Density-based Modality detection function ---
      # if data is not excluded
      if(excl_ind==0) {
        
        # noise hyper-parameter conditional on scale
        u_cat <- length(unique(data_i_j))
        # max_th_range <- c(100, 100, 100, 100, 7, 5, 5)
        prop_modecat <- (max(table(data_i_j))/length(data_i_j))
        
        # BS: We deleted this because we only have ordinal data
        # if(v %in% 1:4) { # continuous
        #   base_noise <- 0.035
        #   noise_adj0 <- base_noise + prop_modecat / 5
        #   noise <- noise_adj0 * max_th_range[v]
        # } else { # ordinal
          noise <- prop_modecat
        }
        
        # RERUN 10 times to reduce arbitrariness of specific noise draws
        v_M <- rep(NA, 10)
        l_M <- list()
        for(r in 1:10) { # do 10 reruns
          l_M[[r]] <- DensMMdet(data_i_j, n=n, noise=noise, adjust=2)
          v_M[r] <- l_M[[r]]$M
        }
        
        # Add skewness 
        m_skew[i,j] <- moments::skewness(data_i_j)
        
        # obtain most frequent modality from the 10 runs
        tb <- table(v_M)
        m_BC[i,j] <- as.numeric(names(tb)[which.max(tb)]) # if equal, take smaller one
        den_out <- l_M[[which(v_M == m_BC[i,j])[1] ]] # save density of first one with selected #modes
        # Store density estimates
        a_density[i, j, 1, ] <- den_out$den_x    
        a_density[i, j, 2, ] <- den_out$den_y
            
    }
    
  }
  output <- list()
  output$mode<- m_BC
  output$skew <- m_skew
  output
  
}



# Sliding window plot ---------------------------------------------------
# This function computes the sliding mean or variance of an item
# across all participants
sliding_summary <- function(data, 
                        item, 
                        n_day,
                        beeps = 4,
                        fill = "#0464A3",
                        stat = "var",
                        ymin = 0,
                        ymax = 3,
                        xmin = 0, 
                        xmax = 345,
                        ...){

# check if the statistic is variance or mean and assign the corresponding function and string
if(stat == "var"){
  stat_fn <- stats::var
  stat_str <- "Variance"
}
if(stat == "mean"){
  stat_fn <- mean
  stat_str <- "Mean"
}

# filter data for the specified item, arrange by user and counter, 
# apply rolling function for the specified statistic, 
# calculate mean and standard deviation, and plot the results
data %>% 
  # filter for the specified item
  filter(item == {{item}}) %>% 
  # group by user
  group_by(user_id) %>% 
  # arrange by counter within each group
  arrange(counter, .by_group = TRUE) %>%
  # apply rolling function withspecify window width
  # specify function to apply, and remove NA values
  summarize(item_roll = zoo::rollapply(answer_id, 
                                       width = n_day*beeps, 
                                       FUN = stat_fn,
                                       na.rm = TRUE,
                                       ...)) %>% 
  # create a time variable
  mutate(time = dplyr::row_number()) %>% 
  # group by time
  group_by(time) %>% 
  # calculate mean and standard deviation
  summarize(item_roll_mean = mean(item_roll, na.rm = TRUE),
            item_roll_sd = sd(item_roll, na.rm = TRUE)) %>% 
  # plot mean over time
  ggplot(aes(x = time, y = item_roll_mean))+
  # add line
  geom_line()+
  # apply theme
  theme_warnd()+
  # add ribbon for standard deviation, specify fill color and transparency
  geom_ribbon(aes(ymin = item_roll_mean - item_roll_sd, 
                  ymax = item_roll_mean + item_roll_sd), 
              fill = fill, alpha = 0.5)+
  # specify y-axis and x-axis limits
  coord_cartesian(ylim = c(ymin, ymax),
                  xlim = c(xmin, xmax))+
  # label x-axis and y-axis, create title and caption
  labs(x = "Time",
       y = stat_str,
       title = paste0(stat_str, " of Item ", item),
       caption = paste0("±1 SD as Ribbon, solid line as ", 
                        n_day, 
                        "-day moving average"))
  
}

# This function plots summaries for a single individual
sliding_individual <- function(data, 
                               user,
                               items, 
                               n_day = 3,
                               beeps = 4,
                               fill = "#0464A3",
                               stat = "var",
                               ymin = 0,
                               ymax = 3,
                               xmin = 0, 
                               xmax = 345){
  
  # check if the statistic is variance or mean and assign the corresponding function and string
  if(stat == "var"){
    stat_fn <- stats::var
    stat_str <- "Variance"
  }
  if(stat == "mean"){
    stat_fn <- mean
    stat_str <- "Mean"
  }
  
  df <- data
  
  df %>% 
    # filter for the specified user and items
    dplyr::filter(user_id == {{user}}) %>% 
    dplyr::filter(item %in% {{items}}) %>% 
    # group by user and item
    dplyr::group_by(user_id, item) %>% 
    # arrange by counter within each group
    dplyr::arrange(counter, .by_group = TRUE) %>%
    # remove grouping
    dplyr::ungroup() %>% 
    # group by user and item again
    dplyr::group_by(user_id, item) %>% 
    # apply rolling function, specify window width, function to apply, and remove NA values
    dplyr::summarize(item_roll = zoo::rollapply(answer_id, 
                                                width = n_day*beeps, 
                                                FUN = stat_fn, 
                                                # extend with previous/later values if not enough values to compute aggregation
                                                fill = "extend", 
                                                na.rm = TRUE)) %>% 
    # create a time variable
    dplyr::mutate(time = row_number()) %>% 
    # group by time
    dplyr::group_by(time) %>% 
    # plot item_roll over time, color by item
    ggplot(aes(x = time, y = item_roll, col = item))+
    # add line
    geom_line()+
    # apply theme
    theme_warnd()+
    # specify y-axis and x-axis limits
    coord_cartesian(ylim = c(ymin, ymax),
                    xlim = c(xmin, xmax))+
    # apply color scale
    ggokabeito::scale_color_okabe_ito()+
    # label x-axis and y-axis, create title
    labs(x = "Time",
         y = stat_str,
         title = paste0(stat_str, " of Items ", items))
  
}


# This function computes sliding summaries for multiple individuals
# sliding_multiple function calculates the rolling aggregation (variance or mean) of a specific item's answers over a specified number of days and beeps for multiple users.
# Parameters:
#   - data: The input data frame containing user responses.
#   - users: A vector of user IDs for which the aggregation will be calculated.
#   - item: The specific item for which the aggregation will be calculated.
#   - n_day: The number of days to consider for the rolling aggregation. Default is 3.
#   - beeps: The number of beeps to consider for the rolling aggregation. Default is 4.
#   - fill: The fill color for the plot. Default is "#0464A3".
#   - stat: The type of aggregation to calculate. Can be "var" for variance or "mean" for mean. Default is "var".
#   - ymin: The minimum value for the y-axis of the plot. Default is 0.
#   - ymax: The maximum value for the y-axis of the plot. Default is 3.
#   - xmin: The minimum value for the x-axis of the plot. Default is 0.
#   - xmax: The maximum value for the x-axis of the plot. Default is 345.
#   - end_label: Whether to add labels to the end points of each user's line. Default is FALSE.
#   - ...: Additional arguments to be passed to the aggregation function.

# Returns:
#   - A ggplot object representing the rolling aggregation plot.

# This function plots summaries for multiple individuals
sliding_multiple <- function(data, 
                               users,
                               item, 
                               n_day = 3,
                               beeps = 4,
                               fill = "#0464A3",
                               stat = "var",
                               ymin = 0,
                               ymax = 3,
                               xmin = 0, 
                               xmax = 345,
                               end_label = FALSE,
                               ...){
  
  # check if the statistic is variance or mean and assign the corresponding function and string
  if(stat == "var"){
    stat_fn <- stats::var
    stat_str <- "Variance"
  }
  if(stat == "mean"){
    stat_fn <- mean
    stat_str <- "Mean"
  }
  
  df <- data
  
  # filter for the specified users and item, group by user, arrange by counter within each group,
  # apply rolling function for the specified statistic, calculate standard deviation, and create a time variable
  df_plt <- df %>% 
    # filter for the specified users and item
    dplyr::filter(user_id %in% {{users}}) %>% 
    dplyr::filter(item == {{item}}) %>% 
    # group by user
    dplyr::group_by(user_id) %>% 
    # arrange by counter within each group
    dplyr::arrange(counter, .by_group = TRUE) %>%
    # remove grouping
    dplyr::ungroup() %>% 
    # group by user and item again
    dplyr::group_by(user_id, item) %>% 
    # apply rolling function, 
    # specify window width, function to apply, and remove NA values
    dplyr::summarize(item_roll = zoo::rollapply(answer_id, 
                                                width = n_day*beeps, 
                                                FUN = stat_fn, 
                                                na.rm = TRUE,
                                                align = "center",
                                                # extend with previous/later values if not enough values to compute aggregation
                                                fill = "extend", 
                                                ...),
                     # calculate standard deviation
                     item_sd = sd(answer_id, na.rm = TRUE)) %>% 
    # create a time variable
    dplyr::mutate(time = row_number()) %>% 
    # remove grouping
    dplyr::ungroup()
  
  # calculate maximum, minimum, and middle standard deviation
  max_sd <- max(df_plt$item_sd)
  min_sd <- min(df_plt$item_sd)
  mid_sd <- (max_sd+min_sd)/2
  
  # plot item_roll over time, color by standard deviation, group by user
  plt <- df_plt %>% 
    mutate(user_id = dense_rank(user_id)) %>% 
    ggplot(aes(x = time, y = item_roll, group = user_id, 
               # alpha = item_sd, 
               col = item_sd))+
    # add line
    geom_line()+
    # apply theme
    theme_warnd()+
    # specify y-axis and x-axis limits
    coord_cartesian(ylim = c(ymin, ymax),
                    xlim = c(xmin, xmax))+
    # specify y-axis breaks
    scale_y_continuous(breaks = 1:7)+
    # specify legend position and title
    theme(legend.position = "right",
          legend.title = element_text(face = "plain"))+
    # apply color gradient
    scale_colour_gradient(low = "blue", high = "red",
                          breaks = c(min_sd, mid_sd, max_sd),
                          labels = c("Low", "", "High"))+
    # label x-axis and y-axis, create title
    labs(x = "Time",
         y = stat_str,
         title = paste0(stat_str, " of Items ", item))
  
  # if end_label is TRUE, add labels for the last point of each user
  if(isTRUE(end_label)){
    df_label <- df_plt %>% 
      mutate(user_id = dense_rank(user_id)) %>% 
      # group by user
      dplyr::group_by(user_id) %>% 
      # select the row with the maximum time
      dplyr::slice_max(n = 1, time)
    
    plt <- plt+
      # add labels for the last point of each user
      ggrepel::geom_text_repel(data = df_label, 
                aes(label = user_id), 
                nudge_x = 2,
                hjust = "right",
                arrow = arrow(type = "closed", angle = 25, 
                              length = unit(0.2, "cm")),
                segment.linetype = 5)
    
    }
  
  # return the plot
  return(plt)
}



# Plot TS with marginal ---------------------------------------------------
# This function creates a time series plot, showing the marginal distribution
# of the time series on the side. 
# It has the following inputs: 
# - df: Dataframe
# - id: ID of the individual 
# - items: Items to be displayed. String. 
# - sum_stat: TRUE/FALSE. Compute and display mean, sd, rmssd?
# - rolling_XXX: Options for rolling window aggregation for the time series. 
# - stat_fn: Summary function for the rolling window aggregation. Default is "mean"

plot_ts_side <- function(df, 
                         id, 
                         items,
                         rolling = FALSE,
                         sum_stat = TRUE,
                         rolling_beep = NULL,
                         rolling_days = NULL,
                         rolling_stat = NULL,
                         stat_fn = "mean"){
  # If sum_stat is TRUE, calculate the mean, standard deviation, and RMSSD of the answer_id for each item
  if(isTRUE(sum_stat)){
    df_stat <- df %>% 
      # filter the dataframe for the specified user_id
      dplyr::filter(user_id == {{id}}) %>% 
      # filter the dataframe for the specified items
      dplyr::filter(item %in% items) %>% 
      # convert the item names to title case
      dplyr::mutate(item = stringr::str_to_title(item)) %>% 
      # add "Item: " before each item name
      dplyr::mutate(item = paste0("Item: ", item)) %>% 
      # group the dataframe by item
      group_by(item) %>% 
      # calculate summary measures and round them for plotting
      summarize(
        mean_ans = paste0("Mean: ",round(mean(answer_id, na.rm = TRUE),2)),
        sd_ans = paste0("SD: ",round(sd(answer_id, na.rm = TRUE),2)),
        rmssd_ans = paste0("RMSSD: ",round(psych::rmssd(answer_id, na.rm = TRUE),2))
      ) 
  }
  
  # for Summary Stat spacing: obtain maximum count number for plot
  maxcount <- df %>% 
    filter(user_id == {{id}}) %>% 
    filter(item %in% items) %>% 
    summarize(maxcount = max(counter, na.rm = TRUE)) %>% 
    pull(maxcount)
  
  # If no rolling window is specified
  if(isFALSE(rolling)){
    # create a plot
    plt <- df %>% 
      # filter the dataframe for the specified user_id and items
      dplyr::filter(user_id == {{id}}) %>% 
      dplyr::filter(item %in% items) %>% 
      # convert the item names to title case
      dplyr::mutate(item = stringr::str_to_title(item)) %>% 
      # add "Item: " before each item name
      dplyr::mutate(item = paste0("Item: ", item)) %>% 
      dplyr::mutate(item = as.factor(item)) %>%
      ggplot(aes(x = counter, y = answer_id,
                 col = item, fill = item))+
      # add a line to the plot
      geom_line()+
      # add a sidebar to the plot
      ggside::geom_ysidebar()+
      # apply a theme to the plot
      theme_warnd()+
      # set y-axis limits
      scale_y_discrete(limits = 1:7)+
      # set x-axis scale and hide x-axis text
      theme(ggside.panel.scale.x = 2,
            ggside.axis.text.x = element_blank())+
      # set the labels for the y-axis, x-axis, and caption
      labs(y = "Answer",
           x = "Counter",
           caption = paste0("User ",id))+
      # add facets to the plot based on the item
      facet_wrap(~item, nrow = length(items))+
      # set the fill and color scales
      ggokabeito::scale_fill_okabe_ito(order = c(5,1,3,4,2,6,7,8,9))+
      ggokabeito::scale_color_okabe_ito(order = c(5,1,3,4,2,6,7,8,9))+
      # hide the legend and set the panel spacing
      theme(legend.position = "none",
            panel.spacing.y=unit(1, "lines"))+
      # add text to the plot for the mean, standard deviation, and RMSSD
      geom_text(data = df_stat,
                mapping = aes(x = 0, y = 7, label = mean_ans),
                color = "grey50",
                hjust = 0,
                vjust = -0.5)+
      geom_text(data = df_stat,
                mapping = aes(x = maxcount*0.2, y = 7, label = sd_ans),
                color = "grey50",
                hjust = 0,
                vjust = -0.5)+
      geom_text(data = df_stat,
                mapping = aes(x = maxcount*0.36, y = 7, label = rmssd_ans),
                color = "grey50",
                hjust = 0,
                vjust = -0.5)
  }    
  
  # With rolling window aggregation
  # code mostly as above, but first create a dataset with rolling window summaries
  if(isTRUE(rolling)){
    df_roll <- df %>% 
      dplyr::filter(user_id == {{id}}) %>% 
      dplyr::filter(item %in% items) %>% 
      dplyr::mutate(item = as.factor(item)) %>% 
      dplyr::arrange(counter, .by_group = TRUE) %>%
      dplyr::ungroup() %>% 
      dplyr::group_by(user_id, item) %>% 
      dplyr::summarize(item_roll = 
                         zoo::rollapply(answer_id, 
                                        width = {{rolling_days}}*{{rolling_beep}}, 
                                        FUN = stat_fn, na.rm = TRUE,
                                          align = "center",
                                              # extend with previous/later
                                              # values if not enough
                                              # values to compute aggregation
                                              fill = "extend" )) %>% 
      dplyr::mutate(time = row_number())
    
    
    
 plt <- df %>% 
      # filter the dataframe for the specified user_id and items
      dplyr::filter(user_id == {{id}}) %>% 
      dplyr::filter(item %in% items) %>% 
      dplyr::mutate(item = as.factor(item)) %>% 
      ggplot(aes(y = answer_id,
                 col = item, fill = item))+
      # add a line to the plot using the rolling dataframe
      geom_line(aes(x = time, y = item_roll), data = df_roll)+
      # add a sidebar to the plot
      ggside::geom_ysidebar()+
      theme_warnd()+
      # set the y-axis limits
      scale_y_discrete(limits = 1:7)+
      # set the x-axis scale and hide the x-axis text
      theme(ggside.panel.scale.x = 2,
            ggside.axis.text.x = element_blank())+
      labs(y = "Answer",
           x = "Counter",
           caption = paste0("User ",id))+
      # add facets to the plot based on the item
      facet_wrap(~item, nrow = length(items))+
      # set the fill and color scales
      ggokabeito::scale_fill_okabe_ito()+
      ggokabeito::scale_color_okabe_ito()+
      theme(legend.position = "none")+
      # add text to the plot for the mean
      geom_text(data = df_stat,
                mapping = aes(x = 0, y = 7, label = mean_ans),
                color = "grey50",
                hjust = 0,
                vjust = -0.5)+
      # add text to the plot for the standard deviation
      geom_text(data = df_stat,
                mapping = aes(x = maxcount*0.2, y = 7, label = sd_ans),
                color = "grey50",
                hjust = 0,
                vjust = -0.5)+
      # add text to the plot for the RMSSD
      geom_text(data = df_stat,
                mapping = aes(x = maxcount*0.36, y = 7, label = rmssd_ans),
                color = "grey50",
                hjust = 0,
                vjust = -0.5)
    
  }
  suppressWarnings(return(plt))
  
}



# Calculate ICC in parallel -----------------------------------------------
# This function calculates the ICC for a given "dat" input in parallel.

# Function to calculate ICC (Intraclass Correlation Coefficient) for a given dataset
calc_icc <- function(dat,
                     predvar = "user_id"){
  # Get unique items
  u_items <- unique(dat$item)
  n_items <- length(u_items)
  
  l_icc <- list()
  # Iterate over each item in parallel using foreach and dopar
  l_icc <- foreach(i = seq(n_items), .packages = "multilevel") %dopar% {
    d_tmp <- subset(dat, item == u_items[i])
    d_tmp <- subset(d_tmp, !is.na(d_tmp$answer_id))
    # Convert predvar to factor
    # (do it in loop because some people might be filtered out)
    d_tmp[,predvar] <- as.factor(d_tmp[,predvar])
    model_formula <- as.formula(paste0("answer_id ~", predvar))
    # calculate ICC for each model/item
    aov_tmp <- try(aov(model_formula, d_tmp))
    icc <- try(multilevel::ICC1(aov_tmp))
    return(icc)
  }
  
  res <- do.call(rbind, l_icc)
  rownames(res) <- u_items
  return(res)
}



# Variance Decomposition --------------------------------------------------
# use function by Schönbrodt (https://gitlab.lrz.de/nicebread/esm-reliability/-/blob/master/helpers/Variance%20decomposition.R)
varDecomp1 <- function(model, digits=3, include_error = FALSE, relative=TRUE, add_overall=TRUE) {
  VAR <- as.data.frame(lme4::VarCorr(model))
  res_var <- VAR$vcov[VAR$grp=="Residual"]	# residual variance on L1
  variances <- VAR[VAR$grp!="Residual", "vcov"]
  names(variances) <- VAR[VAR$grp!="Residual", "grp"]
  stable_variance <- sum(variances)
  full_variance <- stable_variance+res_var
  if (include_error == FALSE) {
    if (relative == TRUE) {
      res <- variances/stable_variance*100
    } else {
      res <- variances
    }
    
    # Danger zone!! lmer changes the order of coefficients, even if the model syntax is the same. Bring into alphabetical order, except "error" which is last.
    res <- res[order(names(res))]
    
  } else {
    variances <- c(variances, Error=res_var)
    if (relative == TRUE) {
      res <- variances/full_variance*100
    } else {
      res <- variances
    }
    
    # Danger zone!! lmer changes the order of coefficients, even if the model syntax is the same. Bring into alphabetical order, except "error" which is last.
    res0 <- res[order(names(res))]
    res <- c(res0[names(res0) != "Error"], res["Error"])
  }
  
  res <- round(res, digits)
  
  if (add_overall == TRUE) {
    res <- c(res, "Overall error variance"=round(stable_variance + res_var, 3))
  }
  
  return(res)
}




# ACF Plotting ------------------------------------------------------------
# Helper function to prepare the data to create the ACF plots. 
#' This function takes in a dataset and an item name, and prepares the autocorrelation
#' (ACF) and partial autocorrelation (PACF) data for that item. It performs the following steps:
#' 1. Filters the dataset to include only the specified item.
#' 2. Filters out users with less than 100 data points for the item.
#' 3. Filters out data points with very small variances.
#' 4. Detrends the data by regressing on time for each participant.
#' 5. Adds missing overnight prompts to ignore overnight effects
#' 6. Calculates PACF for each participant.
#' 7. Calculates ACF for each participant.
#'
#' @param data The dataset containing the item data.
#' @param item_name The name of the item to prepare the ACF and PACF data for.
#' @return A list containing the PACF and ACF dataframes.

prep_acf <- function(data, item_name) {
  # filter for specified item and arrange by counter
  # remove rows with NA in the counter column
  data_item <- data %>%
    dplyr::filter(item == !!item_name) %>%
    dplyr::arrange(counter) %>% 
    filter(!is.na(counter))
  
  # identify users who have more than 100 data points for the specified item
  rel_ids_pacf <- data %>%
    dplyr::filter(item == !!item_name) %>%
    dplyr::count(user_id) %>%
    dplyr::filter(n > 100) %>%
    dplyr::pull(user_id)
  
  # filter the data for the identified users and calculate the variance of answer_id for each user
  # remove users whose variance is less than or equal to 0.5
  data_item_filtered <- data_item %>%
    dplyr::filter(user_id %in% rel_ids_pacf) %>%
    dplyr::group_by(user_id) %>%
    dplyr::mutate(item_var = var(answer_id, na.rm = TRUE)) %>%
    dplyr::filter(item_var > 0.5) %>%
    dplyr::ungroup()
  
  # detrend the data linearly by regressing answer_id on counter for each user
  l_detrend <- list()
  counter <- 0
  for (u in unique(data_item_filtered$user_id)) {
    counter <- counter + 1
    tmp <- subset(data_item_filtered, user_id == u)
    # create a linear model of answer_id as a function of counter
    lm_form <- as.formula("answer_id ~ counter")
    lm_res <- summary(lm(lm_form, data = tmp))
    # replace answer_id with the residuals from the linear model
    tmp[!is.na(tmp["answer_id"]), "answer_id"] <- residuals(lm_res)
    
    l_detrend[[counter]] <- tmp
  }
  
  # combine the detrended data for all users
  df_detrend <- do.call(rbind, l_detrend)
    
  # add overnight prompts to remove effect of nights
  df_detrend_pad <- df_detrend %>%
    dplyr::group_by(user_id, day_num) %>%
    tidyr::complete(prompt_num = seq(1, 5, 1))
  
  # delete irrelevant/missing timepoints
  df_detrend_pad <- df_detrend_pad %>%
    dplyr::ungroup() %>%
    dplyr::filter(!is.na(prompt_num))
  
  
  cnt <- 0
  
# loop to get PACFs
l_pacf <- list()
for (u in unique(df_detrend_pad$user_id)) {
  cnt <- cnt + 1
  print(u)
  # subset the data for the current user
  temp <- subset(df_detrend_pad, user_id == u)
  # extract the answer_id column as a time series
  ts_temp <- temp$answer_id
  # try to calculate the PACF of the time series, 
  # handle any errors by returning NA
  res <- tryCatch(
    {
      stats::pacf(ts_temp, na.action = na.pass, plot = FALSE, lag.max = 10)
    },
    error = function(e) acf <- rep(NA, 26)
  )
  # if the PACF calculation was successful, store the results in the list
  # otherwise, store NA values in the list
  if (is.list(res)) {
    l_pacf[[cnt]] <- data.frame(
      user_id = u,
      pacf = c(0, res$acf),
      lag = 0:dim(res$acf)[1]
    )
  } else {
    l_pacf[[cnt]] <- data.frame(
      user_id = u,
      pacf = rep(NA, 11),
      lag = 0:10
    )
  }
}
# combine PACF results for all users into a single data frame
df_pacf <- do.call(rbind, l_pacf)

# loop to get ACFs
cnt <- 0
l_acf <- list()
for (u in unique(df_detrend_pad$user_id)) {
  cnt <- cnt + 1
  print(u)
  # subset the data for the current user
  temp <- subset(df_detrend_pad, user_id == u)
  # extract the answer_id column as a time series
  ts_temp <- temp$answer_id
  # try to calculate the ACF of the time series 
  # handle any errors by returning NA
  res <- tryCatch(
    {
      stats::acf(ts_temp, na.action = na.pass, plot = FALSE, lag.max = 10)
    },
    error = function(e) acf <- rep(NA, 25)
  )
  # if the ACF calculation was successful, store the results in the list
  # otherwise, store NA values in the list
  if (is.list(res)) {
    l_acf[[cnt]] <- data.frame(
      user_id = u,
      acf = res$acf,
      lag = 0:(dim(res$acf)[1] - 1)
    )
  } else {
    l_acf[[cnt]] <- data.frame(
      user_id = u,
      acf = rep(NA, 11),
      lag = 0:10
    )
  }
}
# combine ACF results for all users into a single data frame
df_acf <- do.call(rbind, l_acf)

# return results as a list
return(list(df_pacf = df_pacf,
            df_acf = df_acf))
}




