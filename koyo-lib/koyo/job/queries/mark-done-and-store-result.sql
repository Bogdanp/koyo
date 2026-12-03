UPDATE
  koyo_jobs
SET
  status = 'done',
  result = $2
WHERE
  id = $1;
