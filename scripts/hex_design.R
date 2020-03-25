# install.packages("hexSticker")
# https://github.com/GuangchuangYu/hexSticker
# https://thenounproject.com/search/?q=lego&i=373150
# https://favicomatic.com/done
# https://rstudio.github.io/distill/basics.html

library(hexSticker)
sticker(~plot(cars, cex=.5, cex.axis=.5, mgp=c(0,.3,0), xlab="", ylab=""),
        package="hexSticker", p_size=20, s_x=.8, s_y=.6, s_width=1.4, s_height=1.2,
        filename="inst/figures/baseplot.png")