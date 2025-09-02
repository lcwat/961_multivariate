## 9/2/25: multivariate visualization techniques

# some useful libraries for multivariate visualization: 
# scatterplot3d (like base R plot with more easy options for multivar. vis)
# plotrix (radial plots like base R plot for quick radial plots)
# rdl (creates html like object that is interactable 3D plot)

library(scatterplot3d)
library(plotrix)
library(rgl)
library(ggplot2)
library(readr)


# examples ----------------------------------------------------------------

# load data
crime <- read_csv("http://datasets.flowingdata.com/crimeRatesByState-formatted.csv")

# create 3d scatterplot, pch=point shape, highlight.3D alters color and type="h"
# draws lines down to bottom plane for ease of visualization
scatterplot3d(
  crime$murder, crime$burglary, crime$motor_vehicle_theft, pch=16,
  highlight.3d=TRUE, type="h", main="3D Scatterplot"
)

# interactable 3D plot from rgl package
plot3d(crime$murder, crime$burglary, crime$motor_vehicle_theft, col="red", size=3)

# subset data into kansas crime
crime.KS=crime[c(18),]
# create single radial/polar plot with data for all crime dimensions for KS
# can apply label names for each dimension
radial.plot(
  crime.KS[, 2:8], labels=colnames(crime[, 2:8]), line.col="red",
  rp.type="p", label.prop=1.1, show.grid.labels=2
)

# create all radial plots for state by state crime rates
stars(
  crime[, 2:8], key.loc=c(14,1.7), labels=crime$state, key.labels=colnames(crime[, 2:8]), 
  col.lines=1:52, lwd=2
)

# clustering to quickly find multivariate relationships between cases (states)
h <- hclust(dist(crime[,2:8]))
# plot dendrogram
plot(h, labels = crime$state)
