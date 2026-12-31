# source model script
source("example_1/ex1_models.R")

## Set up main Figure ####
pdf("figures/figure_4.pdf", width = 12, height=9,
    colormodel = "cmyk")
par(mfrow=c(2,2), adj=0.5) # set up plotting window

### Unconstrained ordination diagram ####
col_list <- rep("darkblue", nrow(we_1_uc_mod$params$theta))
col_list_2 <- rep("blue", nrow(we_1_uc_mod$params$theta))
col_list[which(rownames(we_1_uc_mod$params$theta)=="L.luc")] <- "red"
col_list_2[which(rownames(we_1_uc_mod$params$theta)=="L.luc")] <- "red"
a <- ordiplot.gllvm(we_1_uc_mod, biplot=T, symbols=T, predict.region = "species",
              spp.colors =  col_list, cex.spp = 1.3,
              col.ellips = col_list_2, main="", ylim=c(-2,3), xlim=c(-5,3),pch=1)
title(main = "a", adj = 0,cex.main=2.5)


### correlation plot ####
cr <- getResidualCor(we_1_uc_mod)
cr_ordered <- cr0[order.single(cr0), order.single(cr0)]
cr_col <- rep("darkgrey", nrow(we_1_uc_mod$params$theta))
cr_col[which(rownames(cr_ordered)=="L.luc")] <- "red"
b <- corrplot(cr0[order.single(cr0), order.single(cr0)], diag = TRUE, 
              type = "lower", method = "square", tl.cex = 1.3, tl.srt = 45, 
              tl.col = cr_col)
title(main = "b", adj = 0,cex.main=2.5)

### Concurrent ordination diagram ####

col_list <- (rep("darkblue", 17))
col_list[which(rownames(we_1_cc_mod$params$theta)=="L.luc")] <- "red"
#debugonce(ordiplot.gllvm)
c <- ordiplot.gllvm(we_1_cc_mod, biplot=T, symbols=T, rotate=T, cex.spp = 1.3,
                    cex.env = 1.3,
              spp.colors =  col_list, main="", ylim=c(-2,3), xlim=c(-5,3))
title(main = "c", adj = 0,cex.main=2.5)

### Soil moisture coefficient plot ####
col_list <- (rep("black", 17))
col_list[which(rownames(we_1_cc_mod$params$theta)=="L.luc")] <- "red"
coefplot.gllvm(we_1_cc_mod, which.Xcoef = 4, order = F, cex.ylab = 0.001)
#axis(2, col.axis="white")
axis(2,at=1:17,labels=FALSE)
Map(axis, side=2, at=1:length(col_list), cex.axis =1.3, col.axis=col_list, 
    labels=rownames(we_1_cc_mod$params$theta), lwd=0, las=2)

title(main = "d", adj = 0,cex.main=2.5)

## Save figure ####
dev.off()

