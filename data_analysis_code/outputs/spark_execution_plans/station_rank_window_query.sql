
WITH station_avg AS (
  SELECT origin, rail_line, AVG(daily_ridership) AS average_ridership
  FROM rapidrail_integrated
  WHERE eligible_for_modelling = TRUE
  GROUP BY origin, rail_line
)
SELECT rail_line, origin, average_ridership,
       RANK() OVER (PARTITION BY rail_line ORDER BY average_ridership DESC) AS rank_in_line,
       average_ridership / SUM(average_ridership) OVER (PARTITION BY rail_line) AS share_of_line
FROM station_avg
ORDER BY rail_line, rank_in_line
