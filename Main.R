color_spread = function(nn,pp)
 {
  pp = pp[order(pp[,1]),]
  sapply(
          (0:(nn-1))/(nn-1)
         ,function(xx)
           { 
            above=which(xx<=pp[,1])[1]
            if(above==1) above=2
            below=above-1
            pp[below,2:4]+(pp[above,2:4]-pp[below,2:4])*(xx-pp[below,1])/(pp[above,1]-pp[below,1])
            }
          )
  }

color_palette = color_spread(1001
  ,rbind( c(1  ,.5,.7,.9) # highest will be near orange
         ,c(.5 ,.8,.8,.8)
         ,c(0  ,.95,.8,.6) # lowest near blue
         )
  )
color_palette = apply(color_palette,2,function(xx){rgb(xx[1],xx[2],xx[3])})


