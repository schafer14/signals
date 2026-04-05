

set datafile separator ","
set multiplot layout 3,1 title "Battery Arbitrage Behavior" font "Arial,14"

# Common settings
set grid ytics xtics

# Plot 1: Spot Price
set xlabel "Hour of Day"
set ylabel "Price ($/kWh)"
set yrange [0:*]
set format y "$%.3f"

plot 'results.csv' using 0:4 with lines lw 2 lc rgb '#0060ad' title 'Spot Price'

# Solar & Load
set xlabel "Hour of Day"
set ylabel "Load"
set yrange [0:*]
set format y "%.1f kW"

plot 'results.csv' using 0:3 with lines lw 2 lc rgb '#0060ad' title 'Load', \
     '' using 0:5 with lines lw 2 lc rgb '#FFA500' title 'Solar Generation', \
     '' using 0:6 with lines lw 2 lc rgb '#32CD32' title 'Net Load'

# Plot 2: State of Charge
set ylabel "State of Charge (%)"
set yrange [0:100]
set format y "%.0f%%"

plot 'results.csv' using 0:($1*100) with lines lw 2 lc rgb '#8B4513' title 'Battery SoC', \
      '' using 0:2 with lines lw 2 lc rgb '#2E8B57' title 'Power'

unset multiplot

pause -1 'Press Enter to close'


