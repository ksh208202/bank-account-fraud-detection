# =============================================================================
# 발표용 그림 3장 (compare_3models.ipynb 맨 끝 새 셀에 붙여 넣어 실행)
#  - 앞 절에서 만든 P, Tt, yt, age_t, cut95, policy_eval, single_fge 를 그대로 사용
#  - 분석은 그대로, 보기만 바꿈: 한글 라벨, 큰 글씨, 굵은 선, 가로 눈금 숫자, 나이대마다 범례
#  - 저장: figures/slide_A_age_effect.png, figures/slide_B_score_density.png,
#          figures/slide_E_age_threshold.png  (기존 fig1~3은 그대로 둠)
# =============================================================================
kfont <- switch(Sys.info()[["sysname"]],
  Windows = { windowsFonts(`Malgun Gothic` = windowsFont("Malgun Gothic")); "Malgun Gothic" },
  Darwin  = "AppleGothic",
  "NanumGothic")
dir.create("figures", showWarnings = FALSE)

NAVY <- "#232d64"; GREY <- "#b5b5b5"; RED <- "#d62728"; BLUE <- "#1f77b4"
mname <- c(logistic = "로지스틱", rf = "랜덤포레스트", lightgbm = "LightGBM")
grp   <- c(lt50 = "50세 미만", ge50 = "50세 이상")

# 방식 B(6–7월 전체 오탐률 5%) 기준선 하나로 자를 때의 집단별 탐지율·오탐률
rate_b <- function(col, g) {
  pt <- P[Tt, col]; flag <- pt > cut95(pt, yt); i <- age_t == g
  c(tpr = 100 * mean(flag[i & yt == 1]), fpr = 100 * mean(flag[i & yt == 0]))
}

# ---- A. 추가 정보 효과는 두 나이대에서 비슷하다 -------------------------------
plot_A <- function() {
  par(mfrow = c(1, 2), family = kfont, bg = "transparent", mar = c(5.5, 5, 4, 1),
      cex.axis = 1.35, cex.lab = 1.45, cex.main = 1.7)
  for (g in names(grp)) {
    mat <- sapply(names(mname), function(m)
      c(rate_b(paste0(m, ":basic"), g)[["tpr"]], rate_b(paste0(m, ":full"), g)[["tpr"]]))
    colnames(mat) <- mname
    fp <- sapply(names(mname), function(m) rate_b(paste0(m, ":full"), g)[["fpr"]])
    bp <- barplot(mat, beside = TRUE, ylim = c(0, 95), col = c(GREY, NAVY), border = NA,
                  axes = FALSE, ylab = "사기 탐지율 (%)", main = grp[[g]], space = c(0, 0.6))
    axis(2, at = seq(0, 80, 20), las = 1)
    text(bp, mat + 3.2, sprintf("%.1f", mat), cex = 1.25)
    text(colMeans(bp), apply(mat, 2, max) + 10, sprintf("+%.1f%%p", mat[2, ] - mat[1, ]),
         cex = 1.35, font = 2, col = NAVY)
    if (g == "lt50") legend("topleft", c("기본 정보 16개", "기본 + 추가 정보 34개"), fill = c(GREY, NAVY),
                            border = NA, bty = "n", cex = 1.25)
    mtext(sprintf("이 나이대 정상 고객 오탐률: %s", paste(sprintf("%.1f%%", fp), collapse = " / ")),
          side = 1, line = 3.8, cex = 1.15)
  }
}

# ---- B. 같은 기준선이면 50세 이상 정상 고객이 더 많이 걸린다 (LightGBM) ---------
plot_B <- function(col = "lightgbm:full") {
  pt  <- P[Tt, col]; thr <- cut95(pt, yt); lx <- log10(pmax(pt, 1e-6))
  xl  <- c(-4.2, 0.1)
  par(mfrow = c(2, 1), family = kfont, bg = "transparent", mar = c(4.2, 2, 3.6, 1),
      cex.axis = 1.35, cex.lab = 1.4, cex.main = 1.6)
  for (g in names(grp)) {
    i  <- age_t == g
    dn <- density(lx[i & yt == 0], from = xl[1], to = xl[2])
    df <- density(lx[i & yt == 1], from = xl[1], to = xl[2])
    r  <- rate_b(col, g)
    plot(NA, xlim = xl, ylim = c(0, max(dn$y, df$y) * 1.12), xaxt = "n", yaxt = "n",
         xlab = "", ylab = "", bty = "l",
         main = sprintf("%s — 정상 고객 오탐률 %.1f%%, 사기 탐지율 %.1f%%", grp[[g]], r[["fpr"]], r[["tpr"]]))
    k <- dn$x >= log10(thr)                                   # 기준선을 넘은 정상 = 오탐
    polygon(c(dn$x[k], rev(dn$x[k])), c(dn$y[k], rep(0, sum(k))), col = adjustcolor(RED, 0.25), border = NA)
    lines(dn, col = "grey45", lwd = 3.5); lines(df, col = NAVY, lwd = 3.5)
    abline(v = log10(thr), col = RED, lty = 2, lwd = 3)
    axis(1, at = -4:0, labels = c("0.0001", "0.001", "0.01", "0.1", "1"))
    mtext("사기 점수 (로그 눈금)", side = 1, line = 2.8, cex = 1.15)
    if (g == "lt50") legend("topright", c("정상 신청", "사기 신청", "기준선 (전체 정상 고객의 5%)", "기준선을 넘은 정상 = 오탐"),
                            col = c("grey45", NAVY, RED, adjustcolor(RED, 0.35)), lwd = c(3.5, 3.5, 3, NA),
                            lty = c(1, 1, 2, NA), pch = c(NA, NA, NA, 15), pt.cex = 2.6, bty = "n", cex = 1.15)
  }
}

# ---- E. 50세 이상 기준선만 조정하면 (LightGBM, 전체 오탐률 5% 고정) --------------
plot_E <- function(col = "lightgbm:full") {
  grid <- seq(0.04, 0.15, by = 0.0025)
  m <- t(sapply(grid, function(f) policy_eval(col, f)))
  s <- single_fge[[col]]
  pts <- rbind(policy_eval(col, s), policy_eval(col, 0.08), policy_eval(col, 0.05))
  par(family = kfont, bg = "transparent", mar = c(5.5, 5.5, 4.5, 1),
      cex.axis = 1.35, cex.lab = 1.45, cex.main = 1.6)
  plot(100 * grid, m[, "탐지_전체"], type = "n", xlim = c(4, 17.3), ylim = c(40, 78), las = 1, bty = "l", xaxt = "n",
       xlab = "50세 이상 정상 고객 오탐률 (%)   ※ 전체 오탐률은 5%로 고정",
       ylab = "사기 탐지율 (%)", main = "50세 이상 기준선만 조정할 때 (LightGBM)")
  abline(v = 100 * c(s, 0.08, 0.05), lty = 3, col = "grey55", lwd = 1.5)
  mtext(c("두 나이대 같게", "8%", "기준선 하나(현재)"), side = 3, line = 0.3, cex = 1.1,
        at = 100 * c(0.05, 0.08, s))
  lines(100 * grid, m[, "탐지_미만"], lwd = 3, lty = 2, col = BLUE)
  lines(100 * grid, m[, "탐지_이상"], lwd = 3, lty = 2, col = RED)
  lines(100 * grid, m[, "탐지_전체"], lwd = 4.5, col = "black")
  points(100 * c(s, 0.08, 0.05), pts[, "탐지_전체"], pch = 19, cex = 1.8)
  text(100 * c(s, 0.08, 0.05), pts[, "탐지_전체"] + 2.6, sprintf("%.1f", pts[, "탐지_전체"]), cex = 1.3, font = 2)
  axis(1, at = seq(4, 14, 2))
  n <- length(grid)                                          # 범례 대신 선 끝에 이름 달기
  text(100 * grid[n] + 0.15, m[n, c("탐지_이상", "탐지_전체", "탐지_미만")],
       c("50세 이상", "전체", "50세 미만"), pos = 4, cex = 1.3, font = 2, col = c(RED, "black", BLUE), xpd = TRUE)
}

png("figures/slide_A_age_effect.png",     width = 13, height = 5.6, units = "in", res = 200, bg = "transparent"); plot_A(); invisible(dev.off())
png("figures/slide_B_score_density.png",  width = 12, height = 7.5, units = "in", res = 200, bg = "transparent"); plot_B(); invisible(dev.off())
png("figures/slide_E_age_threshold.png",  width = 11, height = 6,   units = "in", res = 200, bg = "transparent"); plot_E(); invisible(dev.off())
cat("저장: figures/slide_A_age_effect.png, figures/slide_B_score_density.png, figures/slide_E_age_threshold.png\n")

# ---- R. ROC 곡선: 오탐률 0~20% 구간 확대 (6–7월, 세 모형 × 기본/전체) -----------
#  - compare_3models.ipynb 11절 그림 1 오른쪽 패널을 발표용으로 다시 그림 (분석은 그대로)
#  - 한글 라벨, 큰 글씨, 투명 배경, 범례에 AUC(전체 / 기본), 오탐률 5% 지점에 점
#  - 앞 절의 P, Tt, yt, cut95 와 위의 kfont, NAVY, mname 을 그대로 사용
plot_R <- function() {
  roc_xy <- function(y, p, n_pts = 400) {          # 11절과 같은 계산
    thr <- unique(quantile(p, probs = seq(0, 1, length.out = n_pts), type = 1))
    t(sapply(c(Inf, rev(thr), -Inf), function(t) c(mean(p[y == 0] > t), mean(p[y == 1] > t))))
  }
  auc1 <- function(y, p) {                          # 4절 auc_fn 과 같은 순위 공식
    r <- rank(p); n1 <- sum(y == 1); n0 <- sum(y == 0)
    (sum(r[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
  }
  ord  <- c("lightgbm", "logistic", "rf")
  mcol <- c(lightgbm = NAVY, logistic = "#d24a24", rf = "#8c8c8c")
  par(family = kfont, bg = "transparent", mar = c(5.4, 5.8, 5.2, 1.2),
      cex.axis = 1.35, cex.lab = 1.45, cex.main = 1.6)
  plot(NA, xlim = c(0, 20), ylim = c(0, 90), xaxs = "i", yaxs = "i", bty = "l", xaxt = "n", yaxt = "n",
       xlab = "오탐률 (정상 고객 중 걸린 비율, %)", ylab = "사기 탐지율 (%)", main = "")
  title(main = "ROC 곡선 (6–7월, 오탐률 0~20% 구간)", line = 2.6)
  mtext("실선 = 전체 정보 34개 · 점선 = 기본 정보 16개", side = 3, line = 0.8, cex = 1.15, col = "grey25")
  axis(1, at = seq(0, 20, 5)); axis(2, at = seq(0, 80, 20), las = 1)
  abline(h = seq(20, 80, 20), col = "grey85", lwd = 1)
  abline(v = 5, lty = 2, col = "grey30", lwd = 2.2)
  text(5.25, 86, "오탐률 5% = 왼쪽 막대그래프", pos = 4, cex = 1.15, col = "grey20")
  for (m in rev(ord)) for (cfg in c("basic", "full")) {
    xy <- roc_xy(yt, P[Tt, paste0(m, ":", cfg)])
    lines(100 * xy[, 1], 100 * xy[, 2], col = mcol[[m]],
          lwd = if (cfg == "full") 4.2 else 2.6, lty = if (cfg == "full") 1 else 2)
  }
  for (m in ord) {                                   # 오탐률 5%(방식 B)에서의 탐지율 = 왼쪽 막대의 '전체 정보'
    pt <- P[Tt, paste0(m, ":full")]
    points(5, 100 * mean(pt[yt == 1] > cut95(pt, yt)), pch = 21, bg = mcol[[m]], col = "white", cex = 2.1, lwd = 1.5)
  }
  auc_f <- sapply(ord, function(m) auc1(yt, P[Tt, paste0(m, ":full")]))
  auc_b <- sapply(ord, function(m) auc1(yt, P[Tt, paste0(m, ":basic")]))
  legend("bottomright", inset = c(0.02, 0.04), title = "AUC   전체 / 기본", title.adj = 0.1,
         legend = sprintf("%s   %.3f / %.3f", mname[ord], auc_f, auc_b),
         col = mcol[ord], lwd = 4.2, seg.len = 2.2, bty = "n", cex = 1.25, y.intersp = 1.3)
  invisible(rbind(전체 = auc_f, 기본 = auc_b))
}

png("figures/slide_R_roc_zoom.png", width = 7.8, height = 6.6, units = "in", res = 200, bg = "transparent"); print(round(plot_R(), 3)); invisible(dev.off())
cat("저장: figures/slide_R_roc_zoom.png\n")
