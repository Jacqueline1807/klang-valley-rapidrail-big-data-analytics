
SELECT day_of_week, weekday_name,
       CASE WHEN holiday_any_region = 1 THEN 'Public holiday' ELSE 'Non-holiday' END AS holiday_status,
       COUNT(*)                           AS observations,
       AVG(daily_ridership)               AS mean_ridership,
       PERCENTILE_APPROX(daily_ridership, 0.5) AS approx_median
FROM rapidrail_integrated
WHERE eligible_for_modelling = TRUE
GROUP BY day_of_week, weekday_name,
         CASE WHEN holiday_any_region = 1 THEN 'Public holiday' ELSE 'Non-holiday' END
ORDER BY day_of_week, holiday_status
