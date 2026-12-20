
SELECT date,
       SUM(daily_ridership)   AS total_ridership,
       AVG(daily_ridership)   AS mean_station_ridership,
       COUNT(DISTINCT origin) AS stations_covered,
       COUNT(*)               AS observations
FROM rapidrail_integrated
WHERE eligible_for_modelling = TRUE
GROUP BY date
ORDER BY date
