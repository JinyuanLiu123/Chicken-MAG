library(ggplot2)
library(ggpubr)
library(dplyr)
library(gridExtra)
setwd("D:/鸡MAG")
alpha_results <- read.csv("alpha_diversity_results.csv")
alpha_results$Group <- factor(alpha_results$Group)
cat("Alpha多样性数据维度:", dim(alpha_results), "\n")
cat("分组情况:\n")
print(table(alpha_results$Group))
group_colors <- c("Guizhou" = "#8ECFC9", "Sichuan" = "#ffBE7A", 
                  "Jiangsu" = "#FA7F6F", "Yunnan" = "#82B0D2")

comparisons_list <- list(
  c("Guizhou", "Sichuan"), 
  c("Guizhou", "Jiangsu"),
  c("Guizhou", "Yunnan"), 
  c("Sichuan", "Jiangsu"),
  c("Sichuan", "Yunnan"), 
  c("Jiangsu", "Yunnan")
)
create_violin_plots <- function(alpha_df) {
  plots <- list()
  plots[[1]] <- ggplot(alpha_df, aes(x = Group, y = Shannon, fill = Group)) +
    geom_violin(alpha = 0.7, trim = FALSE) +
    geom_boxplot(width = 0.15, fill = "white", alpha = 0.8, outlier.shape = NA) +
    geom_jitter(width = 0.1, alpha = 0.6, size = 1, height = 0) +
    stat_compare_means(
      comparisons = comparisons_list,
      method = "wilcox.test",
      label = "p.signif",
      tip.length = 0.01,
      vjust = 0.5,
      size = 3
    ) +
    stat_compare_means(
      method = "kruskal.test", 
      label = "p.format",
      label.x = 1.5, 
      label.y = max(alpha_df$Shannon, na.rm = TRUE) * 1.05,
      size = 4
    ) +
    labs(
      title = "A. Shannon Diversity Index", 
      y = "Shannon Index", 
      x = ""
    ) +
    theme_minimal() +
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1, size = 10),
      axis.text.y = element_text(size = 10),
      plot.title = element_text(size = 12, face = "bold"),
      legend.position = "none"
    ) +
    scale_fill_manual(values = group_colors) +
    scale_y_continuous(expand = expansion(mult = c(0.05, 0.1)))  # 为p值留出空间
plots[[2]] <- ggplot(alpha_df, aes(x = Group, y = Richness, fill = Group)) +
    geom_violin(alpha = 0.7, trim = FALSE) +
    geom_boxplot(width = 0.15, fill = "white", alpha = 0.8, outlier.shape = NA) +
    geom_jitter(width = 0.1, alpha = 0.6, size = 1, height = 0) +
    stat_compare_means(
      comparisons = comparisons_list,
      method = "wilcox.test",
      label = "p.signif",
      tip.length = 0.01,
      vjust = 0.5,
      size = 3
    ) +
    stat_compare_means(
      method = "kruskal.test", 
      label = "p.format",
      label.x = 1.5, 
      label.y = max(alpha_df$Richness, na.rm = TRUE) * 1.05,
      size = 4
    ) +
    labs(
      title = "B. Species Richness", 
      y = "Number of MAGs", 
      x = ""
    ) +
    theme_minimal() +
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1, size = 10),
      axis.text.y = element_text(size = 10),
      plot.title = element_text(size = 12, face = "bold"),
      legend.position = "none"
    ) +
    scale_fill_manual(values = group_colors) +
    scale_y_continuous(expand = expansion(mult = c(0.05, 0.1)))
  plots[[3]] <- ggplot(alpha_df, aes(x = Group, y = Simpson, fill = Group)) +
    geom_violin(alpha = 0.7, trim = FALSE) +
    geom_boxplot(width = 0.15, fill = "white", alpha = 0.8, outlier.shape = NA) +
    geom_jitter(width = 0.1, alpha = 0.6, size = 1, height = 0) +
    stat_compare_means(
      comparisons = comparisons_list,
      method = "wilcox.test",
      label = "p.signif",
      tip.length = 0.01,
      vjust = 0.5,
      size = 3
    ) +
    stat_compare_means(
      method = "kruskal.test", 
      label = "p.format",
      label.x = 1.5, 
      label.y = max(alpha_df$Simpson, na.rm = TRUE) * 1.05,
      size = 4
    ) +
    labs(
      title = "C. Simpson Diversity Index", 
      y = "Simpson Index", 
      x = ""
    ) +
    theme_minimal() +
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1, size = 10),
      axis.text.y = element_text(size = 10),
      plot.title = element_text(size = 12, face = "bold"),
      legend.position = "none"
    ) +
    scale_fill_manual(values = group_colors) +
    scale_y_continuous(expand = expansion(mult = c(0.05, 0.1)))
  plots[[4]] <- ggplot(alpha_df, aes(x = Group, y = Evenness, fill = Group)) +
    geom_violin(alpha = 0.7, trim = FALSE) +
    geom_boxplot(width = 0.15, fill = "white", alpha = 0.8, outlier.shape = NA) +
    geom_jitter(width = 0.1, alpha = 0.6, size = 1, height = 0) +
    stat_compare_means(
      comparisons = comparisons_list,
      method = "wilcox.test",
      label = "p.signif",
      tip.length = 0.01,
      vjust = 0.5,
      size = 3
    ) +
    stat_compare_means(
      method = "kruskal.test", 
      label = "p.format",
      label.x = 1.5, 
      label.y = max(alpha_df$Evenness, na.rm = TRUE) * 1.05,
      size = 4
    ) +
    labs(
      title = "D. Pielou's Evenness", 
      y = "Evenness", 
      x = ""
    ) +
    theme_minimal() +
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1, size = 10),
      axis.text.y = element_text(size = 10),
      plot.title = element_text(size = 12, face = "bold"),
      legend.position = "none"
    ) +
    scale_fill_manual(values = group_colors) +
    scale_y_continuous(expand = expansion(mult = c(0.05, 0.1)))
  
  return(plots)
}

cat("生成Alpha多样性小提琴图...\n")
violin_plots <- create_violin_plots(alpha_results)
combined_plot <- grid.arrange(
  grobs = violin_plots, 
  ncol = 2, 
  nrow = 2,
  top = "Alpha Diversity Analysis with Statistical Significance"
)
ggsave("alpha_diversity_violin_with_stats.pdf", combined_plot, 
       width = 14, height = 12, dpi = 300)
cat("Alpha多样性小提琴图已保存为: alpha_diversity_violin_with_stats.pdf\n")
cat("\n=== Alpha多样性详细统计检验结果 ===\n")
perform_statistical_tests <- function(data, variable_name) {
  cat("\n", variable_name, "指数统计检验:\n")
  kruskal_test <- kruskal.test(as.formula(paste(variable_name, "~ Group")), data = data)
  cat("Kruskal-Wallis检验:\n")
  cat("  Chi-squared =", round(kruskal_test$statistic, 4), 
      ", df =", kruskal_test$parameter, 
      ", p-value =", format.pval(kruskal_test$p.value, digits = 4), "\n")
  if (kruskal_test$p.value < 0.05) {
    cat("\n两两比较 (Wilcoxon检验，BH校正):\n")
    groups <- levels(data$Group)
    pairwise_results <- data.frame()
    
    for (i in 1:(length(groups)-1)) {
      for (j in (i+1):length(groups)) {
        group1 <- groups[i]
        group2 <- groups[j]
        
        data1 <- data[data$Group == group1, variable_name]
        data2 <- data[data$Group == group2, variable_name]
        
        wilcox_test <- wilcox.test(data1, data2, exact = FALSE)
        
        pairwise_results <- rbind(pairwise_results, 
                                  data.frame(
                                    Comparison = paste(group1, "vs", group2),
                                    W = round(wilcox_test$statistic, 2),
                                    p_value = wilcox_test$p.value
                                  )
        )
      }
    }
    
    pairwise_results$adjusted_p <- p.adjust(pairwise_results$p_value, method = "BH")
    pairwise_results$Significance <- ifelse(pairwise_results$adjusted_p < 0.001, "***",
                                            ifelse(pairwise_results$adjusted_p < 0.01, "**",
                                                   ifelse(pairwise_results$adjusted_p < 0.05, "*", "ns")))
    
    print(pairwise_results)
  } else {
    cat("\n整体检验不显著 (p > 0.05)，无需进行两两比较\n")
  }
  
  cat("\n描述性统计:\n")
  desc_stats <- data %>%
    group_by(Group) %>%
    summarise(
      N = n(),
      Mean = round(mean(.data[[variable_name]], na.rm = TRUE), 3),
      Median = round(median(.data[[variable_name]], na.rm = TRUE), 3),
      SD = round(sd(.data[[variable_name]], na.rm = TRUE), 3),
      Min = round(min(.data[[variable_name]], na.rm = TRUE), 3),
      Max = round(max(.data[[variable_name]], na.rm = TRUE), 3)
    )
  print(desc_stats)
  
  return(kruskal_test$p.value)
}
shannon_p <- perform_statistical_tests(alpha_results, "Shannon")
richness_p <- perform_statistical_tests(alpha_results, "Richness")
simpson_p <- perform_statistical_tests(alpha_results, "Simpson")
evenness_p <- perform_statistical_tests(alpha_results, "Evenness")
stat_summary <- data.frame(
  Index = c("Shannon", "Richness", "Simpson", "Evenness"),
  Kruskal_Wallis_p = c(shannon_p, richness_p, simpson_p, evenness_p),
  Significance = ifelse(c(shannon_p, richness_p, simpson_p, evenness_p) < 0.001, "***",
                        ifelse(c(shannon_p, richness_p, simpson_p, evenness_p) < 0.01, "**",
                               ifelse(c(shannon_p, richness_p, simpson_p, evenness_p) < 0.05, "*", "ns")))
)

write.csv(stat_summary, "alpha_diversity_statistical_summary.csv", row.names = FALSE)
cat("\n统计摘要已保存为: alpha_diversity_statistical_summary.csv\n")

cat("\n=== Alpha多样性分析完成 ===\n")
cat("生成的图形文件: alpha_diversity_violin_with_stats.pdf\n")
cat("统计摘要文件: alpha_diversity_statistical_summary.csv\n")
cat("\n显著性标记说明:\n")
cat("ns: p ≥ 0.05\n")
cat("*: p < 0.05\n")
cat("**: p < 0.01\n")
cat("***: p < 0.001\n")

create_pairwise_pvalue_table <- function(data, variable_name) {
  groups <- levels(data$Group)
  n_groups <- length(groups)
  pvalue_matrix <- matrix(NA, nrow = n_groups, ncol = n_groups)
  rownames(pvalue_matrix) <- groups
  colnames(pvalue_matrix) <- groups
  diag(pvalue_matrix) <- 1
  pairwise_results <- data.frame()
  
  for (i in 1:(n_groups-1)) {
    for (j in (i+1):n_groups) {
      group1 <- groups[i]
      group2 <- groups[j]
      data1 <- data[data$Group == group1, variable_name]
      data2 <- data[data$Group == group2, variable_name]
      wilcox_test <- wilcox.test(data1, data2, exact = FALSE)
      pvalue_matrix[i, j] <- wilcox_test$p.value
      pvalue_matrix[j, i] <- wilcox_test$p.value
      pairwise_results <- rbind(pairwise_results, 
                                data.frame(
                                  Variable = variable_name,
                                  Group1 = group1,
                                  Group2 = group2,
                                  W_statistic = round(wilcox_test$statistic, 4),
                                  P_value = wilcox_test$p.value
                                )
      )
    }
  }
  pairwise_results$Adjusted_P_value <- p.adjust(pairwise_results$P_value, method = "BH")
  pairwise_results$Significance <- ifelse(pairwise_results$Adjusted_P_value < 0.001, "***",
                                          ifelse(pairwise_results$Adjusted_P_value < 0.01, "**",
                                                 ifelse(pairwise_results$Adjusted_P_value < 0.05, "*", "ns")))
  
  pairwise_results$P_value_formatted <- format.pval(pairwise_results$P_value, digits = 4)
  pairwise_results$Adjusted_P_value_formatted <- format.pval(pairwise_results$Adjusted_P_value, digits = 4)
  
  return(list(
    pairwise_table = pairwise_results,
    pvalue_matrix = pvalue_matrix
  ))
}

cat("\n=== 生成组间比较P值表格 ===\n")
all_pairwise_results <- list()
shannon_results <- create_pairwise_pvalue_table(alpha_results, "Shannon")
all_pairwise_results$Shannon <- shannon_results$pairwise_table
cat("\nShannon指数组间比较P值:\n")
print(shannon_results$pairwise_table[, c("Group1", "Group2", "P_value_formatted", "Adjusted_P_value_formatted", "Significance")])
richness_results <- create_pairwise_pvalue_table(alpha_results, "Richness")
all_pairwise_results$Richness <- richness_results$pairwise_table
cat("\nRichness指数组间比较P值:\n")
print(richness_results$pairwise_table[, c("Group1", "Group2", "P_value_formatted", "Adjusted_P_value_formatted", "Significance")])
simpson_results <- create_pairwise_pvalue_table(alpha_results, "Simpson")
all_pairwise_results$Simpson <- simpson_results$pairwise_table
cat("\nSimpson指数组间比较P值:\n")
print(simpson_results$pairwise_table[, c("Group1", "Group2", "P_value_formatted", "Adjusted_P_value_formatted", "Significance")])
evenness_results <- create_pairwise_pvalue_table(alpha_results, "Evenness")
all_pairwise_results$Evenness <- evenness_results$pairwise_table
cat("\nEvenness指数组间比较P值:\n")
print(evenness_results$pairwise_table[, c("Group1", "Group2", "P_value_formatted", "Adjusted_P_value_formatted", "Significance")])
combined_pairwise_table <- do.call(rbind, all_pairwise_results)
rownames(combined_pairwise_table) <- NULL
write.csv(combined_pairwise_table, "alpha_diversity_pairwise_pvalues_detailed.csv", row.names = FALSE)
cat("\n详细的两两比较P值表格已保存为: alpha_diversity_pairwise_pvalues_detailed.csv\n")
simplified_table <- combined_pairwise_table[, c("Variable", "Group1", "Group2", "Adjusted_P_value_formatted", "Significance")]
colnames(simplified_table) <- c("Alpha_Diversity_Index", "Group_1", "Group_2", "Adjusted_P_Value", "Significance")
write.csv(simplified_table, "alpha_diversity_pairwise_pvalues_simplified.csv", row.names = FALSE)
cat("简化的两两比较P值表格已保存为: alpha_diversity_pairwise_pvalues_simplified.csv\n")
create_summary_table <- function(combined_table) {
  summary_list <- list()
  indices <- unique(combined_table$Variable)
  for (index in indices) {
    index_data <- combined_table[combined_table$Variable == index, ]
    comparisons <- paste(index_data$Group1, "vs", index_data$Group2)
    summary_list[[index]] <- data.frame(
      Comparison = comparisons,
      Adjusted_P_Value = index_data$Adjusted_P_value_formatted,
      Significance = index_data$Significance
    )
  }
  
  return(summary_list)
}
summary_tables <- create_summary_table(combined_pairwise_table)
for (index_name in names(summary_tables)) {
  filename <- paste0("alpha_diversity_", tolower(index_name), "_pairwise_pvalues.csv")
  write.csv(summary_tables[[index_name]], filename, row.names = FALSE)
  cat(paste0(index_name, "指数的两两比较P值表格已保存为: ", filename, "\n"))
}
if (require(knitr)) {
  library(knitr)
  cat("\n=== Alpha多样性组间比较统计摘要 ===\n")
  for (index in c("Shannon", "Richness", "Simpson", "Evenness")) {
    cat(paste0("\n**", index, "指数:**\n"))
    index_table <- simplified_table[simplified_table$Alpha_Diversity_Index == index, 
                                    c("Group_1", "Group_2", "Adjusted_P_Value", "Significance")]
    print(kable(index_table, format = "simple", caption = paste(index, "指数组间比较")))
  }
}

significance_explanation <- data.frame(
  Symbol = c("***", "**", "*", "ns"),
  Meaning = c("p < 0.001", "p < 0.01", "p < 0.05", "p ≥ 0.05"),
  Description = c("高度显著", "很显著", "显著", "不显著")
)

write.csv(significance_explanation, "significance_symbols_explanation.csv", row.names = FALSE)
cat("\n显著性符号说明表格已保存为: significance_symbols_explanation.csv\n")
cat("\n=== Alpha多样性分析完整结果 ===\n")
cat("生成的文件:\n")
cat("1. alpha_diversity_violin_with_stats.pdf - 带显著性标记的小提琴图\n")
cat("2. alpha_diversity_statistical_summary.csv - 整体统计检验摘要\n")
cat("3. alpha_diversity_pairwise_pvalues_detailed.csv - 详细的两两比较P值表格\n")
cat("4. alpha_diversity_pairwise_pvalues_simplified.csv - 简化的两两比较P值表格\n")
cat("5. alpha_diversity_[index]_pairwise_pvalues.csv - 各指数的单独P值表格\n")
cat("6. significance_symbols_explanation.csv - 显著性符号说明\n")
cat("\n统计分析完成！所有组间比较的P值表格已生成并保存。\n")