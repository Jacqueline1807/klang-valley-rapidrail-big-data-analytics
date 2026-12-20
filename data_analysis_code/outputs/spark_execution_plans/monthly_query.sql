
SELECT year, month,
       SUM(daily_ridership)   AS monthly_ridership,
       AVG(daily_ridership)   AS mean_station_day,
       COUNT(DISTINCT date)   AS observed_days,
       COUNT(DISTINCT origin) AS stations_covered
FROM rapidrail_integrated
WHERE eligible_for_modelling = TRUE
GROUP BY year, month
ORDER BY year, month
