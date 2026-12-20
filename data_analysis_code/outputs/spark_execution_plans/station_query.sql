
SELECT origin, rail_line,
       SUM(daily_ridership)         AS total_ridership,
       AVG(daily_ridership)         AS average_ridership,
       STDDEV_SAMP(daily_ridership) AS sd_ridership,
       COUNT(DISTINCT date)         AS observed_days
FROM rapidrail_integrated
WHERE eligible_for_modelling = TRUE
GROUP BY origin, rail_line
ORDER BY average_ridership DESC
