library(ggplot2)
library(readr)
pcoa_scores <- read_csv("D:/鸡MAG/beta_diversity_pcoa_scores.csv")
group_colors <- c("Guizhou" = "#8ECFC9",
                  "Sichuan" = "#ffBE7A",
                  "Jiangsu" = "#FA7F6F",
                  "Yunnan"  = "#82B0D2")
pcoa_plot <- ggplot(pcoa_scores,
                    aes(x = PCoA1, y = PCoA2, color = Group, shape = Group)) +
  geom_point(size = 3, alpha = 0.8) +
  stat_ellipse(level = 0.68, linetype = 2, size = 0.8) +
  labs(title = "PCoA – Bray-Curtis Distance",
       x = sprintf("PCoA1 (%.1f%%)",
                   100 * sum(pcoa_scores$PCoA1^2) / sum(pcoa_scores$PCoA1^2 + pcoa_scores$PCoA2^2)),
       y = sprintf("PCoA2 (%.1f%%)",
                   100 * sum(pcoa_scores$PCoA2^2) / sum(pcoa_scores$PCoA1^2 + pcoa_scores$PCoA2^2))) +
  scale_color_manual(values = group_colors) +
  scale_shape_manual(values = c(16, 17, 18, 19)) +
  theme_minimal(base_size = 14) +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"))
ggsave("beta_diversity_pcoa.pdf", pcoa_plot, width = 10, height = 8)