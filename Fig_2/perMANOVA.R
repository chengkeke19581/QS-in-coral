otu_table<-read.csv("nmds-bacteria.csv",row.names=1,check.names=FALSE)
otu_table<-t(otu_table)
group=read.csv("nmds-bacteria-group.csv",header = T)
library(vegan)
ad1=adonis2(otu_table~Sample,data=group,permutations = 999,method="bray")
ad1
ad2<-anosim(otu_table,group$group,permutations = 999, distance = "bray")  
ad2

# 加载包
library(vegan)
library(ggplot2)
library(pairwiseAdonis)
library(ggordiplots)

# ---------------------- 1. 计算距离矩阵（Bray-Curtis，微生物组最常用） ----------------------
set.seed(123) # 固定随机种子，保证置换结果可重复
dist_bray <- vegdist(otu_table, method = "bray")

# ---------------------- 2. PERMANOVA (adonis2) ----------------------
# by = "margin" 是主流；permutations 设置置换次数，一般 999
permanova <- adonis2(dist_bray ~ Sample, data = group, permutations = 999, by = "margin")
permanova


# ---------------------- 3. PERMDISP / betadisper 组内离散度检验（方差齐性） ----------------------
bd <- betadisper(dist_bray, group$group)
anova(bd)          # 全局离散度差异
permutest(bd)      # 置换检验版本（更推荐用于群落）

# ---------------------- 4. 校正后的两两比较 pairwise PERMANOVA ----------------------
# p.adjust = "fdr" FDR校正；也可选 "bonferroni"

set.seed(123) # 固定种子，保证置换可重复
dist_bray <- vegdist(otu_table, method = "bray")
group$group <- factor(group$group)

# ---------------------- 1. 全局PERMANOVA & PERMDISP（不变） ----------------------
permanova_global <- adonis2(dist_bray ~ group, data = group, permutations = 999, by = "margin")
bd <- betadisper(dist_bray, group$group)
permdisp_test <- permutest(bd, permutations = 999)

# ---------------------- 2. 手动两两PERMANOVA（不调用pairwiseAdonis） ----------------------
groups <- levels(group$group)
comb <- combn(groups, 2, simplify = FALSE) # 生成所有两两组合
res_list <- list()

for(i in seq_along(comb)){
  g1 <- comb[[i]][1]
  g2 <- comb[[i]][2]
  # 筛选这两个组的样本
  sub_group <- group[group$group %in% c(g1, g2), ]
  sub_dist <- dist_bray[rownames(sub_group), rownames(sub_group)]
  # 两两PERMANOVA
  fit <- adonis2(sub_dist ~ group, data = sub_group, permutations = 999, by = "margin")
  res_list[[i]] <- data.frame(
    comparison = paste0(g1, " vs ", g2),
    R2 = fit$R2[1],
    p_raw = fit$`Pr(>F)`[1]
  )
}

# 合并结果 + FDR校正
pair_df <- do.call(rbind, res_list)
pair_df$p_fdr <- p.adjust(pair_df$p_raw, method = "fdr")
# 换成 Bonferroni: p.adjust(pair_df$p_raw, method = "bonferroni")
pair_df
