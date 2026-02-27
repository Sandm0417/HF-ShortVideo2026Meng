data <- read.csv("D:\\Users\\SANDM\\data.csv")
Bilibili.data <- data %>% filter(platform == 1)
TikTok.data <- data %>% filter(platform == 2)

# Bilibili
Bilibili.data %>%
    tbl_summary(
        by = "uploader",  
        include = c("likes","comments","saves","shares","duration"),
        statistic = list(
            all_continuous() ~ "{median}({p25}，{p75})",
            all_categorical() ~ "{n} ({p}%)"
        ),
        digits = all_continuous() ~ 1,
        missing = "no"      ) %>%
    add_p() %>%
    bold_labels()

Bilibili.data %>%
    tbl_summary(
        by = "content",  
        include = c("likes","comments","saves","shares","duration"),
        statistic = list(
            all_continuous() ~ "{median}({p25}，{p75})",
            all_categorical() ~ "{n} ({p}%)"
        ),
        digits = all_continuous() ~ 1,
        missing = "no"     ) %>%
    add_p() %>%      bold_labels()

# TikTok

TikTok.data %>%
    tbl_summary(
        by = "uploader", 
        include = c("likes","comments","saves","shares","duration"),
        statistic = list(
            all_continuous() ~ "{median}({p25}，{p75})",
            all_categorical() ~ "{n} ({p}%)"
        ),
        digits = all_continuous() ~ 1,
        missing = "no"      ) %>%
    add_p() %>%  
    bold_labels()

TikTok.data %>%
    tbl_summary(
        by = "comtent",          include = c("likes","comments","saves","shares","duration"),
        statistic = list(
            all_continuous() ~ "{median}({p25}，{p75})",
            all_categorical() ~ "{n} ({p}%)"
        ),
        digits = all_continuous() ~ 1,
        missing = "no"      ) %>%
    add_p() %>%  
    bold_labels()

#### Video Source Distribution ####

all_uploader <- data %>% 
    group_by(uploader) %>% 
    summarise(Quantity = n()) %>% 
    mutate(Proportion = paste0(round(Quantity/sum(Quantity)*100,1),"%")) %>%
    mutate(uploader = case_when(
        uploader == 1 ~ "Professional individuals",
        uploader == 2 ~ "Nonprofessional individuals",
        uploader == 3 ~ "Professional institutions",
        uploader == 4 ~ "Nonprofessional institutions"
    ))

ggplot(all_uploader, aes(x = 2, y = Quantity, fill = factor(uploader))) +
    geom_col(width = 1, color = "white", size = 2) +
    coord_polar("y", start = 0) +
    geom_text(aes(label = paste0(Quantity,"(",ratio,")")), 
              position = position_stack(vjust = 0.3), size = 3, color = "black") +
    scale_fill_manual(values = c("#B0D6A9","#FC757B","#FDCD94","#3C9BC9")) +  
    labs(fill = "Uploader") +
    theme_void() +
    theme(plot.title = element_text(hjust = 0.5, size = 14, face = "bold"),
          legend.title = element_text(size = 12, face = "bold"),
          legend.position = "right")


uploader_2 <- data %>%
    group_by(platform, uploader) %>%  
    summarise( = n(Quantity), .groups = "drop") %>%
    group_by(platform) %>%  
    mutate(Proportion = Quantity / sum(Quantity)) %>%  
    mutate(uploader = factor(uploader,  
                             levels = c(1,2,3,4),
                             labels = c("Professional individuals",
                                        "Professional institutions",
                                        "Nonprofessional individuals",
                                        "Nonprofessional institutions")))

ggplot(uploader_2, aes(x = platform, y = Proportion, fill = uploader)) +
    geom_bar(stat = "identity", width = 0.5) +  
    scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.25)) + 
    scale_fill_manual(
        values = c("Professional individuals" = "#FDCD94",
                   "Professional institutions" = "#3C9BC9",
                   "Nonprofessional individuals" = "#B0D6A9",
                   "Nonprofessional institutions" = "#FC757B"),
        breaks = c("Professional individuals",
                   "Professional institutions",
                   "Nonprofessional individuals",
                   "Nonprofessional institutions")
    ) +
    labs(y = "Proportion", fill = "Uploader") +  
    theme_classic() +  
    theme(
        legend.position = "right",
        axis.title.x = element_text(size = 12),
        axis.title.y = element_text(size = 12),
        legend.title = element_text(size = 12)
    )

#### GQS ####
library(plotrix)

GQS_data <- data %>%
    group_by(X.1GQS) %>%
    summarise(Quantity = n(), .groups = "drop") %>%
    arrange(X.1GQS) %>%  
    mutate(Proportion = paste0(round(Quantity/sum(Quantity)*100,1),"%")) %>%
    mutate(GQS = factor(X.1GQS, levels = unique(X.1GQS), labels = as.character(unique(X.1GQS))))

GQS_values <- GQS_data$Quantity
GQS_labels <- paste0(GQS_data$Quantity, " (", GQS_data$Proportion, ")")
score_names <- GQS_data$GQS
pie_colors <- c("#fee3ce","#eabaa1","#dc917b","#d16d5b")

par(mar = c(1, 1, 1, 8), xpd = TRUE)  

pie3D(
    GQS_values,
    labels = GQS_labels,
    col = pie_colors,
    main = "",               
    explode = 0.05,
    theta = 1.2,
    start = 0.7,
    radius = 1,
    labelcex = 0.9,
    labelcol = "black",
    border = NA               )

pdf("GQS_score.pdf", width = 7, height = 5)
par(mar = c(1, 1, 1, 8), xpd = TRUE)

pie3D(
    GQS_values,
    labels = GQS_labels,
    col = pie_colors,
    main = "",
    explode = 0.05,
    theta = 1.2,
    start = 0.7,
    radius = 1,
    labelcex = 0.9,
    labelcol = "black",
    border = NA
)
dev.off()


cat("GQS评分分布统计：\n")
print(GQS_data)

tiff("GQS_legend.tif", width = 300, height = 400, res = 300, units = "px")
par(mar = c(0, 0, 0, 0))
plot.new()

legend(
    x = "center",
    legend = score_names,
    fill = pie_colors,       
    border = NA,            
    title = "GQS scores",    
    bty = "n",               
    cex = 0.9,               
    x.intersp = 0.5,        
    y.intersp = 1.2          )
dev.off()
cat("GQS_legend.tif\n")

#### mDISCERN ####
mDISCERN_data <- data %>%
    group_by(X.1mDISCERN) %>%
    summarise( = n(Quantity), .groups = "drop") %>%
    arrange(X.1mDISCERN) %>%  
    mutate(Proportion = paste0(round(Quantity/sum(Quantity)*100,1),"%")) %>%
    mutate(mDISCERN = factor(X.1mDISCERN, levels = unique(X.1mDISCERN), labels = as.character(unique(X.1mDISCERN))))

mDISCERN_values <- mDISCERN_data$Quantity
mDISCERN_labels <- paste0(mDISCERN_data$Quantity, " (", mDISCERN_data$Proportion, ")")
score_names <- mDISCERN_data$mDISCERN
pie_colors <- c(
    "mDISCERN1" = "#cfeadf",  
    "mDISCERN2" = "#a4cbb7",  
    "mDISCERN3" = "#81b095",  
    "mDISCERN4" = "#669877",
    "mDISCERN5" = "#4d7e54")

par(mar = c(1, 1, 1, 8), xpd = TRUE)  pie3D(
    mDISCERN_values,
    labels = mDISCERN_labels,
    col = pie_colors,
    main = "",                    explode = 0.05,
    theta = 1.2,
    start = 0.7,
    radius = 1,
    labelcex = 0.9,
    labelcol = "black",
    border = NA               
)
#### PEMAT ####
PEMAT_U_data <- data %>%
    group_by(X.1PEMAT_U) %>%
    summarise(Proportion  = n(), .groups = "drop") %>%
    arrange(X.1PEMAT_U) %>%  
    mutate(Proportion  = paste0(round(Quantity/sum(Quantity)*100,1),"%")) %>%
    mutate(PEMAT_U = factor(X.1PEMAT_U, levels = unique(X.1PEMAT_U), labels = as.character(unique(X.1PEMAT_U))))

PEMAT_U_values <- PEMAT_U_data$Quantity
PEMAT_U_labels <- paste0(PEMAT_U_data$Quantity, " (", PEMAT_U_data$Proportion , ")")
score_names <- PEMAT_U_data$PEMAT_U
pie_colors <- c(
    "PEMAT_U31" = "#E8EEF6",  
    "PEMAT_U38" = "#CBDCEC",  
    "PEMAT_U46" = "#9DBFDC",  
    "PEMAT_U54" = "#689CC8",
    "PEMAT_U62" = "#4682B4",
    "PEMAT_U69" = "#346695",
    "PEMAT_U77" = "#2B5279",
    "PEMAT_U85" = "#274665",
    "PEMAT_U92" = "#253C55")
par(mar = c(1, 1, 1, 8), xpd = TRUE)  

pie3D(
    PEMAT_U_values,
    labels = PEMAT_U_labels,
    col = pie_colors,
    main = "",               
    explode = 0.05,
    theta = 1.2,
    start = 0.7,
    radius = 1,
    labelcex = 0.9,
    labelcol = "black",
    border = NA               )


PEMAT_A_data <- data %>%
    group_by(X.1PEMAT_A) %>%
    summarise(Quantity = n(), .groups = "drop") %>%
    arrange(X.1PEMAT_A) %>%  
    mutate(Proportion = paste0(round(Quantity/sum(Quantity)*100,1),"%")) %>%
    mutate(PEMAT_A = factor(X.1PEMAT_A, levels = unique(X.1PEMAT_A), labels = as.character(unique(X.1PEMAT_A))))

PEMAT_A_values <- PEMAT_A_data$Quantity
PEMAT_A_labels <- paste0(PEMAT_A_data$Quantity, " (", PEMAT_A_data$Proportion, ")")
score_names <- PEMAT_A_data$PEMAT_A
pie_colors <- c(
    "PEMAT_A0" = "#ebcce2",  
    "PEMAT_A25" = "#dda1be",  
    "PEMAT_A50" = "#c87d98",  
    "PEMAT_A75" = "#b25f79",
    "PEMAT_A100" = "#9b3f5c")

par(mar = c(1, 1, 1, 8), xpd = TRUE)  

pie3D(
    PEMAT_A_values,
    labels = PEMAT_A_labels,
    col = pie_colors,
    main = "",                
    explode = 0.05,
    theta = 1.2,
    start = 0.7,
    radius = 1,
    labelcex = 0.9,
    labelcol = "black",
    border = NA               )


#### 
library(car)

plot_data <- data %>%
    mutate(platform = ifelse(platform == 1, "Bilibili", "TikTok")) %>% 
    pivot_longer(
        cols = c(X.1mDISCERN, X.1GQS, X.1PEMAT_U, X.1PEMAT_A),
        names_to = "score_index",
        values_to = "score_value"
    ) %>%
    group_by(platform, score_index) %>%
    summarise(
        
        median_score = median(score_value, na.rm = TRUE),
        iqr_score = IQR(score_value, na.rm = TRUE)/2,
        .groups = "drop"
    ) %>%
    mutate(
        score_index = factor(score_index,
                             levels = c("X.1mDISCERN", "X.1GQS", "X.1PEMAT_U", "X.1PEMAT_A"),
                             labels = c("mDISCERN", "GQS", "PEMAT-U", "PEMAT-A")
        ),
        group = case_when(
            score_index %in% c("mDISCERN", "GQS") ~ "group1_1to5",
            score_index %in% c("PEMAT-U", "PEMAT-A") ~ "group2_0to100"
        )
    )

# 2.  
get_p_value <- function(data, var_name) {
    dat_bili <- na.omit(data[data$平台==1, var_name])
    dat_tiktok <- na.omit(data[data$平台==2, var_name])
    norm_bili <- shapiro.test(dat_bili)$p.value > 0.05
    norm_tiktok <- shapiro.test(dat_tiktok)$p.value > 0.05
    norm_ok <- norm_bili & norm_tiktok
    levene_ok <- leveneTest(data[[var_name]] ~ factor(data$平台), data=data)$"Pr(>F)"[1] > 0.05
    
    if(norm_ok & levene_ok){
        p_val <- t.test(dat_bili, dat_tiktok, var.equal = TRUE)$p.value
        method <- "Independent samples t-test"
    } else {
        p_val <- wilcox.test(dat_bili, dat_tiktok)$p.value
        method <- "Mann-Whitney U rank-sum test"
    }
    return(list(p_val=p_val, method=method))
}

# P-value
score_vars <- c("X.1mDISCERN", "X.1GQS", "X.1PEMAT_U", "X.1PEMAT_A")
p_result <- lapply(score_vars, function(x) get_p_value(data, x))
names(p_result) <- score_vars

p_value_df <- tibble(
    score_index = factor(score_vars,
                         levels = score_vars,
                         labels = c("mDISCERN", "GQS", "PEMAT-U", "PEMAT-A")
    ),
    p_val = sapply(p_result, function(x) x$p_val),
    p_label = paste0("P = ", round(sapply(p_result, function(x) x$p_val), 3)),
    group = case_when(
        score_index %in% c("mDISCERN", "GQS") ~ "group1_1to5",
        score_index %in% c("PEMAT-U", "PEMAT-A") ~ "group2_0to100"
    )
)

# 3.  
plot_func <- function(data_sub, p_sub, ylab, ylim, filename) {
    ggplot(data_sub, aes(x = score_index, y = median_score, fill = platform)) +
        geom_col(position = position_dodge(width = 0.7), width = 0.6, color = "white", linewidth = 0.3) +
        
        geom_errorbar(
            aes(ymin = median_score - iqr_score, ymax = median_score + iqr_score),
            position = position_dodge(width = 0.7), width = 0.2, color = "black", linewidth = 0.4
        ) +
        geom_text(
            data = p_sub, aes(x = score_index, y = ylim[1]+0.2, label = p_label),
            inherit.aes = FALSE, size = 3.3, color = "black", fontface = "bold"
        ) +
        scale_fill_manual(values = c(Bilibili =  "#ebf0b5", TikTok = "#a0d292")) +
        labs(x = "", y = ylab, fill = "platform") +
        coord_cartesian(ylim = ylim) +
        theme_bw() +
        theme(
            legend.position = "top", legend.title = element_text(size = 11, face = "bold"),
            legend.text = element_text(size = 10), axis.title.y = element_text(size = 11, face = "bold"),
            axis.text = element_text(size = 10, color = "black"), panel.grid = element_blank(),
            panel.border = element_blank(), axis.line.y = element_line(color = "black"),
            axis.text.x = element_text(vjust = 1)
        )
    ggsave(filename, width = 5, height = 5, dpi = 300)
    cat(paste0("✅ ", filename, " Saved successfully！\n"))
}

# 4. 
# Figure1：mDISCERN+GQS (1-5score)
data_group1 <- filter(plot_data, group == "group1_1to5")
p_group1 <- filter(p_value_df, group == "group1_1to5")
plot_func(
    data_sub = data_group1,
    p_sub = p_group1,
    ylab = "Median (1-5)",
    ylim = c(0, 5.5),
    filename = "Figure1_mDISCERN+GQS.pdf"
)

# Figure2：PEMAT-U+PEMAT-A (0-100%)，
data_group2 <- filter(plot_data, group == "group2_0to100")
p_group2 <- filter(p_value_df, group == "group2_0to100")
plot_func(
    data_sub = data_group2,
    p_sub = p_group2,
    ylab = "Median (%)",
    ylim = c(0, 105),
    filename = "Figure2_PEMAT.pdf"
)


cat("\n===== results =====\n")
for(i in 1:length(score_vars)){
    cat(paste0(gsub("X.1","",score_vars[i]),"：",p_result[[i]]$method,"\n"))
}


#### === ####

uploader_labels <- c("Professional individuals", "Nonprofessional individuals", 
                     "Professional institutions", "Nonprofessional institutions")
data$uploader_factor <- factor(data$uploader, levels = 1:4, labels = uploader_labels)

custom_colors <- c("#F7A6AC", "#EEC78A", "#CBE4B1", "#B8E5FA")

# GQS
p1 <- ggplot(data, aes(x = uploader_factor, y = X.1GQS, fill = uploader_factor)) +
    geom_violin(alpha = 0.85, width = 0.85, color = "gray30", size = 0.5) +
    geom_boxplot(width = 0.1, fill = "white", alpha = 0.6, outlier.shape = NA, 
                 color = "gray30", size = 0.5) +
    stat_summary(fun = median, geom = "point", shape = 21, size = 1.5, fill = "red") +
    scale_fill_manual(values = custom_colors) +
    scale_y_continuous(breaks = 1:5, limits = c(0.8, 5.5)) +
    labs(x = NULL, y = "GQS Score") +
    theme_minimal() +
    theme(legend.position = "none",
          axis.title.y = element_text(face = "bold"),
          axis.text.x = element_text(face = "bold"))

ggsave("GQS_Violin.pdf", plot = p1, width = 8, height = 6)

# mDISCERN
p2 <- ggplot(data, aes(x = uploader_factor, y = X.1mDISCERN, fill = uploader_factor)) +
    geom_violin(alpha = 0.85, width = 0.85, color = "gray30", size = 0.5) +
    geom_boxplot(width = 0.1, fill = "white", alpha = 0.6, outlier.shape = NA, 
                 color = "gray30", size = 0.5) +
    stat_summary(fun = median, geom = "point", shape = 21, size = 1.5, fill = "red") +
    scale_fill_manual(values = custom_colors) +
    scale_y_continuous(breaks = 1:5, limits = c(0.8, 5.5)) +
    labs(x = NULL, y = "mDISCERN Score") +
    theme_minimal() +
    theme(legend.position = "none",
          axis.title.y = element_text(face = "bold"),
          axis.text.x = element_text(face = "bold"))

ggsave("mDISCERN_Violin.pdf", plot = p2, width = 8, height = 6)

# PEMAT-U
p3 <- ggplot(data, aes(x = uploader_factor, y = X.1PEMAT_U, fill = uploader_factor)) +
    geom_violin(alpha = 0.85, width = 0.85, color = "gray30", size = 0.5) +
    geom_boxplot(width = 0.1, fill = "white", alpha = 0.6, outlier.shape = NA, 
                 color = "gray30", size = 0.5) +
    stat_summary(fun = median, geom = "point", shape = 21, size = 1.5, fill = "red") +
    scale_fill_manual(values = custom_colors) +
    scale_y_continuous(breaks = seq(30, 100, 10), limits = c(25, 100)) +
    labs(x = NULL, y = "PEMAT-U (%)") +
    theme_minimal() +
    theme(legend.position = "none",
          axis.title.y = element_text(face = "bold"),
          axis.text.x = element_text(face = "bold"))

ggsave("PEMAT_U_Violin.pdf", plot = p3, width = 8, height = 6)

# PEMAT-A
p4 <- ggplot(data, aes(x = uploader_factor, y = X.1PEMAT_A, fill = uploader_factor)) +
    geom_violin(alpha = 0.85, width = 0.85, color = "gray30", size = 0.5) +
    geom_boxplot(width = 0.1, fill = "white", alpha = 0.6, outlier.shape = NA, 
                 color = "gray30", size = 0.5) +
    stat_summary(fun = median, geom = "point", shape = 21, size = 1.5, fill = "red") +
    scale_fill_manual(values = custom_colors) +
    scale_y_continuous(breaks = seq(0, 100, 20), limits = c(-5, 105)) +
    labs(x = NULL, y = "PEMAT-A (%)") +
    theme_minimal() +
    theme(legend.position = "none",
          axis.title.y = element_text(face = "bold"),
          axis.text.x = element_text(face = "bold"))

ggsave("PEMAT_A_Violin.pdf", plot = p4, width = 8, height = 6)


library(ggplot2)


create_compact_combined_plot <- function(data, score_var, score_label, y_breaks, y_limits) {
    
    contents <- data.frame(
        name = c("Definition", "Symptoms", "Etiology", "Assessment", "Treatment", 
                 "Prognosis", "Complications", "Risk Factors", "Prevention"),
        chinese = c("Definition", "Symptoms", "Causes", "Assessment", "Treatment", "Prognosis", "Complications", "Risk Factors", "Prevention"),
        color = c("#F7A6AC", "#F7B2C7", "#F3BBB1", "#EEC78A", "#EEE9A2", 
                  "#CBE4B1", "#B3DDCB", "#B8E5FA", "#d5bee9"),
        stringsAsFactors = FALSE
    )
    
    plot_list <- list()
    
    for (i in 1:nrow(contents)) {
        content_data <- data[data[[contents$chinese[i]]] == 1, ]
        
        if (nrow(content_data) > 0) {
            content_data$content <- contents$name[i]
            content_data$color <- contents$color[i]
            content_data$score <- content_data[[score_var]]
            plot_list[[i]] <- content_data[, c("content", "color", "score")]
        }
    }
    
    plot_data <- do.call(rbind, plot_list)
    
    if (is.null(plot_data) || nrow(plot_data) == 0) {
        return(ggplot() + labs(title = "No data available"))
    }
    
    plot_data$content <- factor(plot_data$content, levels = contents$name)
    
    color_mapping <- setNames(contents$color, contents$name)
    
    p <- ggplot(plot_data, aes(x = content, y = score, fill = content)) +
        
        geom_violin(width = 0.6, alpha = 0.85, color = "gray30", size = 0.3, trim = TRUE) +
        
        geom_boxplot(width = 0.1, fill = "white", alpha = 0.6, 
                     outlier.shape = NA, color = "gray30", size = 0.25,
                     position = position_dodge(width = 0.6)) +
        stat_summary(fun = median, geom = "point",
                     shape = 21, size = 1, fill = "red", color = "white", stroke = 0.3,
                     position = position_dodge(width = 0.6)) +
        
        scale_fill_manual(values = color_mapping) +
        scale_y_continuous(breaks = y_breaks, limits = y_limits,
                           expand = expansion(mult = c(0.02, 0.05))) +
        
        labs(x = NULL, y = score_label) +
        
        theme_minimal() +
        theme(
            axis.title.y = element_text(face = "bold", size = 11, margin = margin(r = 10)),
            axis.text.x = element_text(angle = 25, hjust = 1, vjust = 1, 
                                       size = 9, face = "bold", color = "gray20"),
            axis.text.y = element_text(size = 9, color = "gray40"),
            legend.position = "none",
            panel.grid.major.x = element_blank(),
            panel.grid.minor.x = element_blank(),
            panel.grid.major.y = element_line(color = "gray92", size = 0.3),
            plot.margin = margin(10, 10, 10, 15),
            panel.background = element_rect(fill = "white", color = NA)
        )
    
    return(p)
}

score_types <- list(
    list(name = "GQS", var = "X.1GQS", label = "GQS Score", 
         breaks = 1:5, limits = c(0.8, 5.5)),
    list(name = "mDISCERN", var = "X.1mDISCERN", label = "mDISCERN Score", 
         breaks = 1:5, limits = c(0.8, 5.5)),
    list(name = "PEMAT_U", var = "X.1PEMAT_U", label = "PEMAT-U (%)", 
         breaks = seq(30, 100, 10), limits = c(25, 100)),
    list(name = "PEMAT_A", var = "X.1PEMAT_A", label = "PEMAT-A (%)", 
         breaks = seq(0, 100, 20), limits = c(-5, 105))
)

for (score in score_types) {
    p <- create_compact_combined_plot(data, score$var, score$label, score$breaks, score$limits)
    
    if (!is.null(p)) {
        filename <- paste0(score$name, "_9Contents_Combined.pdf")
        ggsave(filename, p, width = 11, height = 6)
        cat("Saved:", filename, "\n")
        print(p)
    }
}


#### Spearman ####

library(ggplot2)
library(reshape2)

all_vars <- c("likes","comments","saves","shares","duration",
              "Definition", "Symptoms", "Causes", "Assessment", "Treatment", "Prognosis", "Complications", "Risk Factors", "Prevention",
              "X.1mDISCERN", "X.1GQS", "X.1PEMAT_U", "X.1PEMAT_A")

cor_data <- data[, all_vars]

cor_data <- as.data.frame(lapply(cor_data, function(x) {
    if (is.factor(x)) {
        as.numeric(as.character(x))
    } else if (is.character(x)) {
        as.numeric(x)
    } else {
        as.numeric(x)
    }
}))

english_names <- c("Likes", "Comments", "Favorites", "Shares", "Duration", "Uploader",
                   "Definition", "Symptoms", "Etiology", "Assessment", "Treatment", "Prognosis",
                   "Complications", "RiskFactors", "Prevention",
                   "mDISCERN", "GQS", "PEMAT_U", "PEMAT_A")

names(cor_data) <- english_names

cor_matrix <- cor(cor_data, use = "pairwise.complete.obs", method = "spearman")


create_complete_heatmap <- function(cor_matrix, title = "Complete Correlation Heatmap") {
    cor_melted <- melt(cor_matrix)
    names(cor_melted) <- c("Var1", "Var2", "Correlation")
    
    var_groups <- data.frame(
        Variable = colnames(cor_matrix),
        Group = c(
            rep("Engagement", 5),      # Likes, Comments, Favorites, Shares, Duration
            "Uploader",                # Uploader
            rep("Content Coverage", 9), 
            rep("Quality Scores", 4)   # mDISCERN, GQS, PEMAT_U, PEMAT_A
        )
    )
    
    
    cor_melted$Group1 <- var_groups$Group[match(cor_melted$Var1, var_groups$Variable)]
    cor_melted$Group2 <- var_groups$Group[match(cor_melted$Var2, var_groups$Variable)]
    
    p <- ggplot(cor_melted, aes(x = Var1, y = Var2, fill = Correlation)) +
        geom_tile(color = "white", size = 0.3) +
        
        geom_text(aes(label = ifelse(abs(Correlation) > 0.3 & Var1 != Var2, 
                                     sprintf("%.2f", Correlation), "")),
                  color = "black", size = 2.8, fontface = "bold") +
        
        geom_text(data = subset(cor_melted, Var1 == Var2),
                  aes(label = Var1),
                  color = "black", size = 3, fontface = "bold", angle = 45, hjust = 1) +
        
        scale_fill_gradient2(
            low = "#440154",    
            mid = "#21918c",      
            high = "#fde725",   
            midpoint = 0,
            limits = c(-1, 1),
            name = "Spearman\nCorrelation"
        ) +
        
        scale_x_discrete(expand = c(0, 0)) +
        scale_y_discrete(expand = c(0, 0)) +
        
        labs(
            title = title,
            subtitle = "Spearman Correlation Coefficients (|r| > 0.3 shown)",
            x = NULL,
            y = NULL
        ) +
        
        theme_minimal(base_size = 10) +
        theme(
            plot.title = element_text(hjust = 0.5, face = "bold", size = 14),
            plot.subtitle = element_text(hjust = 0.5, size = 10, color = "gray40"),
            axis.text.x = element_blank(),
            axis.text.y = element_blank(),
            axis.ticks = element_blank(),
            panel.grid = element_blank(),
            legend.position = "right",
            legend.title = element_text(face = "bold", size = 9),
            legend.text = element_text(size = 8),
            plot.margin = margin(20, 20, 20, 20)
        ) +
        
        annotate("rect", xmin = 0.5, xmax = 5.5, ymin = 0.5, ymax = 5.5,
                 fill = NA, color = "#FF6B6B", size = 0.8) +  # Engagement
        annotate("rect", xmin = 5.5, xmax = 6.5, ymin = 5.5, ymax = 6.5,
                 fill = NA, color = "#4ECDC4", size = 0.8) +  # Uploader
        annotate("rect", xmin = 6.5, xmax = 15.5, ymin = 6.5, ymax = 15.5,
                 fill = NA, color = "#FFD166", size = 0.8) +  # Content
        annotate("rect", xmin = 15.5, xmax = 19.5, ymin = 15.5, ymax = 19.5,
                 fill = NA, color = "#06D6A0", size = 0.8) +  # Quality
        coord_fixed()
    
    return(p)
}


complete_heatmap <- create_complete_heatmap(cor_matrix, "Complete Video Variables Correlation Analysis")
print(complete_heatmap)

ggsave("Complete_Correlation_Heatmap.pdf", 
       plot = complete_heatmap,
       width = 12,
       height = 10)

engagement_vars <- english_names[1:5]
quality_vars <- english_names[16:19]
engagement_quality_cor <- cor(cor_data[, engagement_vars], 
                              cor_data[, quality_vars], 
                              use = "pairwise.complete.obs", method = "spearman")

engagement_quality_df <- as.data.frame(engagement_quality_cor)
engagement_quality_melted <- melt(as.matrix(engagement_quality_df))
names(engagement_quality_melted) <- c("Engagement", "Quality", "Correlation")

p1 <- ggplot(engagement_quality_melted, aes(x = Engagement, y = Quality, fill = Correlation)) +
    geom_tile(color = "white", size = 0.5) +
    geom_text(aes(label = sprintf("%.2f", Correlation)), 
              color = "black", size = 4, fontface = "bold") +
    scale_fill_gradient2(
        low = "#440154",
        mid = "#21918c",
        high = "#fde725",
        midpoint = 0,
        limits = c(-1, 1),
        name = "Correlation"
    ) +
    labs(title = "Engagement Metrics vs Quality Scores") +
    theme_minimal() +
    theme(
        plot.title = element_text(hjust = 0.5, face = "bold"),
        axis.text.x = element_text(angle = 45, hjust = 1, face = "bold"),
        axis.text.y = element_text(face = "bold"),
        panel.grid = element_blank()
    ) +
    coord_fixed()

ggsave("Engagement_vs_Quality_Heatmap.pdf", plot = p1, width = 8, height = 6)

content_vars <- english_names[7:15]
content_quality_cor <- cor(cor_data[, content_vars], 
                           cor_data[, quality_vars], 
                           use = "pairwise.complete.obs", method = "spearman")

content_quality_df <- as.data.frame(content_quality_cor)
content_quality_melted <- melt(as.matrix(content_quality_df))
names(content_quality_melted) <- c("Content", "Quality", "Correlation")

p2 <- ggplot(content_quality_melted, aes(x = Content, y = Quality, fill = Correlation)) +
    geom_tile(color = "white", size = 0.5) +
    geom_text(aes(label = sprintf("%.2f", Correlation)), 
              color = "black", size = 3.5, fontface = "bold") +
    scale_fill_gradient2(
        low = "#440154",
        mid = "#21918c",
        high = "#fde725",
        midpoint = 0,
        limits = c(-1, 1),
        name = "Correlation"
    ) +
    labs(title = "Content Coverage vs Quality Scores") +
    theme_minimal() +
    theme(
        plot.title = element_text(hjust = 0.5, face = "bold"),
        axis.text.x = element_text(angle = 45, hjust = 1, face = "bold"),
        axis.text.y = element_text(face = "bold"),
        panel.grid = element_blank()
    ) +
    coord_fixed()

ggsave("Content_vs_Quality_Heatmap.pdf", plot = p2, width = 10, height = 6)

uploader_cor <- cor(cor_data[, "Uploader"], 
                    cor_data[, c(engagement_vars, quality_vars)], 
                    use = "pairwise.complete.obs", method = "spearman")

uploader_df <- data.frame(
    Variable = c(engagement_vars, quality_vars),
    Correlation = as.numeric(uploader_cor)
)

p3 <- ggplot(uploader_df, aes(x = reorder(Variable, Correlation), y = Correlation, fill = Correlation)) +
    geom_bar(stat = "identity", width = 0.7) +
    geom_text(aes(label = sprintf("%.2f", Correlation)), 
              hjust = ifelse(uploader_df$Correlation >= 0, -0.1, 1.1),
              size = 3.5, fontface = "bold") +
    scale_fill_gradient2(
        low = "#440154",
        mid = "#21918c",
        high = "#fde725",
        midpoint = 0,
        limits = c(-1, 1),
        name = "Correlation"
    ) +
    labs(
        title = "Correlation with Uploader Type",
        x = "Variable",
        y = "Correlation Coefficient"
    ) +
    coord_flip() +
    theme_minimal() +
    theme(
        plot.title = element_text(hjust = 0.5, face = "bold"),
        axis.text.y = element_text(face = "bold"),
        legend.position = "none"
    )

ggsave("Uploader_Correlation_Barplot.pdf", plot = p3, width = 9, height = 6)


cat("=== COMPLETE CORRELATION ANALYSIS SUMMARY ===\n\n")

library(Hmisc)
cor_test <- rcorr(as.matrix(cor_data), type = "spearman")

cat("1. STRONG CORRELATIONS (|r| > 0.5, p < 0.05):\n")
strong_cors <- data.frame()
for (i in 1:(nrow(cor_test$r)-1)) {
    for (j in (i+1):ncol(cor_test$r)) {
        r_val <- cor_test$r[i, j]
        p_val <- cor_test$P[i, j]
        if (!is.na(p_val) && abs(r_val) > 0.5 && p_val < 0.05) {
            strong_cors <- rbind(strong_cors, 
                                 data.frame(Var1 = rownames(cor_test$r)[i],
                                            Var2 = colnames(cor_test$r)[j],
                                            r = round(r_val, 3),
                                            p = sprintf("%.4f", p_val)))
        }
    }
}
if (nrow(strong_cors) > 0) {
    print(strong_cors)
} else {
    cat("  No strong correlations found.\n")
}

cat("\n2. QUALITY SCORES INTER-CORRELATIONS:\n")
quality_cor_matrix <- cor_test$r[16:19, 16:19]
quality_p_matrix <- cor_test$P[16:19, 16:19]
for (i in 1:3) {
    for (j in (i+1):4) {
        cat(sprintf("  %s - %s: r = %.3f, p = %.4f\n", 
                    rownames(quality_cor_matrix)[i],
                    colnames(quality_cor_matrix)[j],
                    quality_cor_matrix[i, j],
                    quality_p_matrix[i, j]))
    }
}

cat("\n3. ENGAGEMENT METRICS INTER-CORRELATIONS:\n")
engagement_cor_matrix <- cor_test$r[1:5, 1:5]
engagement_p_matrix <- cor_test$P[1:5, 1:5]
for (i in 1:4) {
    for (j in (i+1):5) {
        cat(sprintf("  %s - %s: r = %.3f, p = %.4f\n", 
                    rownames(engagement_cor_matrix)[i],
                    colnames(engagement_cor_matrix)[j],
                    engagement_cor_matrix[i, j],
                    engagement_p_matrix[i, j]))
    }
}

library(corrplot)
library(Hmisc)

cor_test <- rcorr(as.matrix(cor_data), type = "spearman")
p_matrix <- cor_test$P

pdf("Complete_Correlation_Circle_with_Significance.pdf", width = 12, height = 12)

corrplot(cor_matrix, 
         method = "circle",
         type = "full",
         order = "hclust",
         tl.col = "black",
         tl.srt = 45,
         col = colorRampPalette(c("#440154", "#21918c", "#fde725"))(100),
         title = "Complete Correlation Circle Plot with Significance",
         mar = c(0, 0, 2, 0),
         tl.cex = 0.8,
         
         p.mat = p_matrix, 
         sig.level = c(0.001, 0.01, 0.05),  
         insig = "label_sig",  
         pch.cex = 1.0, 
         pch.col = "black",  
         diag = FALSE)  

dev.off()

cat("\n=== ANALYSIS COMPLETE ===\n")
cat("Generated files:\n")
cat("1. Complete_Correlation_Heatmap.pdf - Full correlation matrix\n")
cat("2. Engagement_vs_Quality_Heatmap.pdf - Engagement vs Quality scores\n")
cat("3. Content_vs_Quality_Heatmap.pdf - Content coverage vs Quality scores\n")
cat("4. Uploader_Correlation_Barplot.pdf - Correlation with uploader type\n")
cat("5. Complete_Correlation_Circle.pdf - Correlation circle plot\n")