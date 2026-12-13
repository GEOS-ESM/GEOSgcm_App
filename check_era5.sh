#!/bin/bash
# check_era5.sh LOCATION CAP_RESTART CAP_RC
# Called by gcm_run.j of the ERA5 replay cases before the model starts: every ERA5 analysis the segment can read must be present
# and readable on the experiment's own disk.  Exit 1 (with a list) otherwise; never touches /css.
loc=$(echo $1)
d0=$(awk '{print $1}' $2)
nd=$(grep '^\s*JOB_SGMT:' $3 | awk '{print $2+0}')
end=$(grep '^\s*END_DATE:' $3 | awk '{print $2}')
last=$(date -d "$d0 + $nd days" +%Y%m%d)
[ "$last" -gt "$end" ] && last=$end
miss=0
need=$(d=$d0; while [ $d -le $last ]; do for h in 00 06 12 18; do echo "$d $h"; done; d=$(date -d "$d + 1 day" +%Y%m%d); done; echo "$(date -d "$last + 1 day" +%Y%m%d) 00")
while read d h; do
  f=$loc/ana/L137/Y${d:0:4}/M${d:4:2}/era5-L137.ana.eta.${d}_${h}z.nc4
  if [ ! -s "$f" ] || ! head -c 8 "$f" > /dev/null 2>&1; then echo "ERA5 file missing or unreadable: $f"; miss=$((miss+1)); fi
done <<< "$need"
if [ $miss -ne 0 ]; then echo "check_era5: $miss file(s) missing (cap_restart $d0, $nd days, END_DATE $end)"; exit 1; fi
echo "check_era5: all ERA5 analyses for $d0 .. $last present in $loc"
exit 0
