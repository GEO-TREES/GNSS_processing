This space contains test data / examples from a few plots in Panama, illustratory figures for the GEO-TREES GNSS protocol document, and code for procesing Emlid Reach data into corrected coordinates. 

https://docs.google.com/document/d/1OhKswemZykDQaX7irfUTQI0AuXsUJuYtQf_9SPV3WI0/edit?tab=t.0

TO DO:

- [ ] Sam recs from time in the field (battery life, logging time, etc.) 3.2 / 3.3.?
- [ ] Sam to send data to John and Fernando
- [ ] Preliminary protocol for the Thais to use

Figures for GNSS protocol:
- [ ] example of BIOMASS R package adjusment of plot based on coordinates
- [ ] map: comparison of 35-min results and handheld points overlaid on CHM at el Charco, to demonstrate accuracy of handheld. 
- [ ] example of float and fix points for 5, 10, 20, 35 min at one point, to show how variable solutions are for short durations
- [ ] map of gigante, with CHM, plot showing points and BIOMASS R output
- [ ] Boxplots showing accuracy, number of sattelites, etc. for 5, 10, 20, 25 min durations.
- [ ] Boxplots showing accuracy, number of sattelites, etc. for PPP vs. local base vs. BCI base. 

Test with additional data processing or collection
- [ ] perform PPP to correct the Gigante local base with global networks
- [ ] add PPP correction to the comparison of BCI base and local-base-to-BCI base
- [ ] test Jerome's suggestion for handheld points (2 points for each corner on 2 different days)
- [ ] test a few longer acquisitions with a local base at El Charco to see if it makes a difference.

Corrections workflow
- [ ] Follow up with Alex Mandel about getting RTKlib running on NASA MAAP
- [ ] Repeatable code for processing Emlid solutions to usable points, following the protocol
- [ ] RTKlib PPP corrections
- [ ] Automatic download of corrected sattelite path data from NASA JPL (EarthData somewhere)
