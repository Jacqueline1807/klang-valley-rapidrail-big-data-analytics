
SELECT rail_line, year, month,
       SUM(daily_ridership)   AS total_ridership,
       AVG(daily_ridership)   AS mean_station_day,
       COUNT(DISTINCT origin) AS stations
FROM rapidrail_integrated
WHERE eligible_for_modelling = TRUE
GROUP BY rail_line, year, month
ORDER BY rail_line, year, month
