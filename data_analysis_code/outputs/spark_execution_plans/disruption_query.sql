
SELECT rail_line,
       CASE WHEN retro_station_primary_other_report_count > 0 THEN 'Report present'
            WHEN retro_station_primary_other_report_count = 0 THEN 'No collected report'
            ELSE 'Unknown' END AS report_status,
       COUNT(*)             AS observations,
       AVG(daily_ridership) AS average_ridership
FROM rapidrail_integrated
WHERE eligible_for_modelling = TRUE AND in_common_report_period = TRUE
GROUP BY rail_line,
         CASE WHEN retro_station_primary_other_report_count > 0 THEN 'Report present'
              WHEN retro_station_primary_other_report_count = 0 THEN 'No collected report'
              ELSE 'Unknown' END
ORDER BY rail_line, report_status
