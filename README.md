This repository contains the GEO-TREES plot geo-location protocol document and code for processing GNSS data.

[GEO-TREES Plot Geo-Location Protocol](https://docs.google.com/document/d/1OhKswemZykDQaX7irfUTQI0AuXsUJuYtQf_9SPV3WI0/edit?tab=t.0)

`./scripts/` contains various scripts for processing GNSS files.

`./panama_example/` contains an analysis of test data collected in Panama in 2026.

`./drawio/` contains diagrams used in the GEO-TREES Plot Geo-Location Protocol.

`./data/` contains small example datasets.

`./pilot_study/` contains scripts for conducting a pilot study to ascertain the minimum viable measurement period length for each survey point, and to check whether the field base-station location is suitable.


TODO: 

* [ ] Sam add recommendations from time in the field to Geo-Location Protocol.
* [ ] Follow up with Alex Mandel about getting RTKlib on NASA MAAP.
* [ ] Create repeatable code for processing RINEX logs and performing PPP corrections.
* [ ] Test longer acquisitions (>35 minutes) with Emlid units for rover and field base-station.
* [ ] Collect more points with handheld GNSS unit at El Charco plot.

