## =====================================================================
## UpSetR 版式定制：左侧收窄视觉比重、右侧主图变小、左侧文字放大
## 输出：upset3.pdf（单页）
## =====================================================================
library(UpSetR)

# 1. 读取三组差异结果 ---------------------------------------------------
de_luxM <- read.csv("luxMvsWT.csv", check.names = FALSE, header = TRUE)
de_luxS <- read.csv("luxSvsWT.csv", check.names = FALSE, header = TRUE)
de_cqsA <- read.csv("cqsAvsWT.csv", check.names = FALSE, header = TRUE)

thresh_padj <- 0.05
thresh_lfc  <- 1

de_list <- list(
  `ΔluxM vs WT` = de_luxM$gene_id[de_luxM$padj < thresh_padj & abs(de_luxM$log2FC) > thresh_lfc],
  `ΔluxS vs WT` = de_luxS$gene_id[de_luxS$padj < thresh_padj & abs(de_luxS$log2FC) > thresh_lfc],
  `ΔcqsA vs WT` = de_cqsA$gene_id[de_cqsA$padj < thresh_padj & abs(de_cqsA$log2FC) > thresh_lfc]
)
sapply(de_list, length)

target_sets <- c("ΔcqsA vs WT", "ΔluxS vs WT", "ΔluxM vs WT")

# 2. 左右宽度比例补丁 ---------------------------------------------------
# UpSetR 内部把画布竖切成 100 列：左栏（集合大小柱 + 集合名）默认占 1:20，
# 右侧主图（交集柱 + 点阵）占 21:100。upset() 没有暴露这个参数，只能改内部函数。
#   left_pct ：左栏占宽百分比，越大 → 左栏越宽、右侧主图越小（默认 20）
#   gutter   ：左栏最左侧留白列数，防止最左边那个刻度数字被画布边缘切掉
patch_layout <- function(left_pct = 34, gutter = 5) {
  f   <- UpSetR:::NoAttBasePlot
  src <- deparse(body(f), width.cutoff = 500)
  src <- gsub("size_bar_right <- 20",
              paste("size_bar_right <-", left_pct - 1), src, fixed = TRUE)
  src <- gsub("matrix_and_mainbar_left <- 21",
              paste("matrix_and_mainbar_left <-", left_pct), src, fixed = TRUE)
  src <- gsub("size_bar_left <- 1",
              paste("size_bar_left <-", gutter), src, fixed = TRUE)
  stopifnot(!any(grepl("size_bar_right <- 20", src, fixed = TRUE)),
            !any(grepl("matrix_and_mainbar_left <- 21", src, fixed = TRUE)))
  body(f) <- parse(text = paste(src, collapse = "\n"))[[1]]
  assignInNamespace("NoAttBasePlot", f, ns = "UpSetR")
  invisible(left_pct)
}

# 3. 分项字号 -----------------------------------------------------------
# text.scale 可传长度为 6 的向量，顺次控制：
#   [1] 主图 y 轴标题   [2] 主图 y 轴刻度   [3] sets.x 轴标题
#   [4] sets.x 轴刻度   [5] 集合名         [6] 柱顶交集数字
# 原来传单个 3 会把 6 项全部放大 3 倍，导致左侧刻度糊成一团、标题被裁。
ts <- c(2.4, 1.8, 2.4, 1.4, 3.4, 2.6)

patch_layout(34)

# 4. 先计算、后作图 -----------------------------------------------------
# UpSetR 1.4.1 里 upset() 只返回 "upset" 对象，真正绘制发生在 print()。
# 因此必须先算好对象，再开设备 print()，否则 cairo_pdf 会多出一张空白首页。
p <- upset(fromList(de_list),
           sets          = target_sets,
           keep.order    = TRUE,
           order.by      = "freq",
           sets.bar.color = c("#d4b9da", "#e5ce81", "#fb6a4a"),
           mainbar.y.label = "Number of DEGs in intersection",
           sets.x.label    = "Total DEGs per comparison",
           mb.ratio      = c(0.66, 0.34),
           text.scale    = ts)

cairo_pdf("upset3.pdf", width = 11, height = 7.4)
print(p)
dev.off()
