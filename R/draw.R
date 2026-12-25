# A plotting hiccup (tiny window, no device) must never block the gift.
draw_quietly <- function(expr) {
  tryCatch(expr, error = function(e)
    say("(Couldn't draw the picture. Try making the Plots pane bigger.)"))
  invisible()
}

party <- c("#FF6B6B", "#FFD166", "#06D6A0", "#4CC9F0", "#F78CDE", "#FFFFFF")

fish_shape <- function(x, y, s, col, dir = 1) {
  a <- seq(0, 2 * pi, length.out = 30)
  polygon(x - dir * s * c(.8, 1.7, 1.7), y + s * c(0, .6, -.6), col = col, border = NA)
  polygon(x + s * cos(a), y + s * .5 * sin(a), col = col, border = NA)
  points(x + dir * s * .55, y + s * .1, pch = 16, cex = s * .09 * zoom(), col = "#06283D")
}

zoom <- function() min(par("pin") / c(7, 4.4))

scene <- function(open = 0, bits = NULL, swim = 0, msg = NULL) {
  old <- par(mar = c(0, 0, 0, 0), bg = "#0A4D68", xpd = NA)
  on.exit(par(old))
  dev.hold(); on.exit(dev.flush(), add = TRUE)
  plot.new()
  plot.window(c(0, 160), c(0, 100), asp = 1, xaxs = "i", yaxs = "i")
  u <- par("usr"); z <- zoom()

  # water, light, sand
  n <- 60; h <- seq(u[3], u[4], length.out = n + 1)
  rect(u[1], h[-(n + 1)], u[2], h[-1], border = NA,
       col = colorRampPalette(c("#05263B", "#0A4D68", "#118AB2"))(n))
  for (i in 0:3) polygon(20 + i * 38 + c(0, 9, -12, -34), c(u[4], u[4], 0, 0),
                         col = adjustcolor("white", .04), border = NA)
  sx <- seq(u[1], u[2], length.out = 80)
  polygon(c(u[1], sx, u[2]), c(u[3], 14 + 2 * sin(sx / 11), u[3]), col = "#C9AE7C", border = NA)

  # coral
  branch <- function(x, y, len, ang, d, col) {
    x2 <- x + len * cos(ang); y2 <- y + len * sin(ang)
    segments(x, y, x2, y2, col = col, lwd = d * 2.4 * z)
    if (d > 1) for (k in c(-.45, .4)) branch(x2, y2, len * .76, ang + k, d - 1, col)
  }
  branch(20, 12, 11, 1.6, 5, "#EF6F6C")
  branch(37, 11, 7, 1.45, 4, "#F2A65A")
  branch(140, 12, 12, 1.55, 5, "#B48EDE")
  branch(124, 11, 6, 1.7, 4, "#EF6F6C")

  # fish
  w <- u[2] - u[1]
  fx <- c(18, 30, 24, 128, 142, 112); fy <- c(68, 61, 54, 70, 60, 50)
  dr <- c(1, 1, 1, -1, -1, -1)
  for (i in 1:6) fish_shape(u[1] + (fx[i] + dr[i] * swim - u[1]) %% w, fy[i], 3 + i %% 3 * .6,
                            c("#FFD166", "#FF9F6B", "#7BDFF2")[i %% 3 + 1], dr[i])

  # gift box (lid hinges at the left)
  if (open > 0) polygon(c(60, 100, 100 + 30 * open, 60 - 30 * open), c(34, 34, 100, 100),
                        col = adjustcolor("#FFF3B0", .28 * open), border = NA)
  th <- open * 1.9
  lid <- function(lx, ly, col, border = NA)
    polygon(56 + lx * cos(th) - ly * sin(th), 34 + lx * sin(th) + ly * cos(th),
            col = col, border = border, lwd = 2 * z)
  rect(58, 10, 102, 34, col = "#D7263D", border = "#6E0F1D", lwd = 2 * z)
  rect(76, 10, 84, 34, col = "#FFD166", border = NA)
  if (open > 0) rect(60, 31.5, 100, 34, col = "#FFF3B0", border = NA)
  lid(c(0, 0, 48, 48), c(0, 8, 8, 0), "#EF3E55", "#6E0F1D")
  lid(c(20, 20, 28, 28), c(0, 8, 8, 0), "#FFD166")
  a <- seq(0, 2 * pi, length.out = 40)
  for (s in c(-1, 1)) lid(24 + s * (6 + 6 * cos(a)), 12 + 4 * sin(a) + s * 0 + 1.5 * cos(a),
                          "#FFD166", "#B8860B")
  lid(24 + 2.4 * cos(a), 11 + 2.4 * sin(a), "#F2B632", "#B8860B")

  if (!is.null(bits)) {
    f <- bits$fishy
    points(bits$x[!f], bits$y[!f], pch = bits$pch[!f], col = bits$col[!f],
           bg = bits$col[!f], cex = bits$cex[!f] * z)
    for (i in which(f)) fish_shape(bits$x[i], bits$y[i], 2, bits$col[i], sign(bits$vx[i]))
  }

  if (!is.null(msg)) {
    txt <- strwrap(msg, 44)
    cx <- min(1.35, 1.35 * 4 / length(txt)) * z
    top <- 94; step <- 7.2 * cx / (1.35 * z)
    bottom <- top - 11 - step * length(txt) - 2
    rect(22, bottom, 138, top + 3, col = adjustcolor("#04202F", .88), border = "#FFD166", lwd = 2 * z)
    text(80, top - 4, "MERRY CHRISTMAS!", col = "#FFD166", font = 2, cex = 1.9 * z)
    text(80, top - 12 - step * (seq_along(txt) - 1), txt, col = "white", font = 2, cex = cx)
  }
}

celebrate <- function(msg, frames = 45, pause = if (interactive()) .05 else 0) {
  scene(); Sys.sleep(pause * 12)
  for (o in seq(0, 1, length.out = 9)) { scene(open = max(o, .01)); Sys.sleep(pause) }
  n <- 260
  b <- data.frame(x = runif(n, 64, 96), y = 34, vx = rnorm(n, 0, 2.3), vy = runif(n, 2, 8.6),
                  col = sample(party, n, TRUE), pch = sample(c(15, 17, 18, 21, 25), n, TRUE),
                  cex = runif(n, .7, 1.6), fishy = seq_len(n) <= 16, stringsAsFactors = FALSE)
  for (i in seq_len(frames)) {
    b$x <- b$x + b$vx + .5 * sin(i / 3 + seq_len(n))
    b$y <- b$y + b$vy
    b$vy <- pmax(b$vy - .42, -1.5)       # confetti sinks slowly under water
    b$vx <- b$vx * .97
    low <- b$y < 5; b$y[low] <- 5; b$vx[low] <- 0
    scene(open = 1, bits = b, swim = i, msg = if (i > 14) msg)
    Sys.sleep(pause)
  }
}
