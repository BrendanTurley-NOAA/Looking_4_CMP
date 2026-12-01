
library(cmocean)

### Share of King Mackerel Landings by Gear Type in a) 2000 and B) 2024

sh_2000 <- c(.548,.124,.321,.007)
sh_2024 <- c(.407,.305,.279,.009)
sum(sh_2000)
1-sum(sh_2024)

com <- cbind(sh_2000, sh_2024)
cols <- cmocean('haline')(5)[-1]

setwd("~/R_projects/King-Mackerel-ESP/figures/plots")
png('kgm_landings_gear_type.png',
    width = 5, height = 5, units = 'in', res = 300, pointsize = 11)
par(mar=c(3,4,3,7))
barplot(com[nrow(com):1, ], 
        las = 1,
        names.arg = c('2000','2024'),
        # main = "Comparison of Shares in 2000 and 2024", 
        ylab = "Share of Landings by Gear Type",
        yaxt = 'n',
        # legend.text = c('TR','GN','HL','O'), 
        col = rev(cols))
axis(2, seq(0,1,0.2), labels = paste0(seq(0,100,20),'%'), las = 1)
legend('topright', xpd = T, inset = c(-0.3, 0),
       legend = c('Troll','Gillnet','Handline','Other'), 
       fill = cols, cex = .8, bty = 'n')
dev.off()
