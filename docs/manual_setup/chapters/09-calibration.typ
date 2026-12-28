#import "../../manual_common/boxes.typ": source-note
#import "../../manual_common/links.typ": input-line, manual-ref

= Calibration and Validation <ch-calibration>

== Data for calibration and validation <sec-calibration-data>

#source-note(<shetran-data-requirements>, part: "section")[Section 6 of the report.]

=== River and spring discharge

The standard method to assess a catchment model is a split-sample simulation. The data are divided into two sets. With the first set the model is calibrated: the parameters are modified until the simulated discharge fits the measured one as well as possible. With the second set it is validated: a simulation is performed and its discharge is compared with the measured one.

SHETRAN is now also validated with a different method, the "blind validation" @ewen1996. The parameters are given appropriate values or ranges of values, and the measured and simulated discharges are compared without any calibration.

Both methods need the discharge of a river or spring.

*Stage/discharge relationship.* The discharge is usually obtained from such a relationship. For single points, the depth of the water (stage) at a point in the river is measured and the flow calculated. With points for a wide variety of flows the relationship is complete, and the discharge is known for any measured water level.
The flow is usually calculated with the velocity-area method, in which the velocity is measured with current meters @shaw1994[pp. 106–112]. A computer program is available that calculates a theoretical stage/discharge relationship for flumes and weirs from their dimensions.

*Comparison of measured and simulated discharge.* SHETRAN can give the flow of any river link or grid element. The data required are specified in a PPD file at the start of the simulation. With SHEGRAPH, a program that makes text files and graphs of SHETRAN output, they can be written as a time series and compared with the measured discharge using standard software.
#cite(<parkin1996>, form: "prose") show such comparisons for a blind validation.

=== Water table and piezometric levels

Water table levels have been used both to calibrate and to validate SHETRAN simulations.

- #cite(<birkinshaw2000-slapton>, form: "prose") calibrated the discharge at the outlet of the Slapton Wood catchment, Devon, UK. The water flow was then validated by comparing simulated water table levels with measurements from eighteen dip wells throughout the catchment. The nitrate component was validated as well.
- #cite(<parkin1999>, form: "prose") simulated a hillslope in West Cumbria. As there were no discharge measurements, the water flow was calibrated with the measured water table levels. The solute component was then validated.

=== Soil moisture or tension

A blind validation was performed for the Slapton Wood catchment with a previous version of SHETRAN @bathurst2004. Besides the discharge and the water table levels, the simulated soil moisture and tension were compared with the measured ones.
As in #cite(<parkin1996>, form: "prose"), a range of parameter values was used. This gave a range of simulated soil moistures and tensions, which was compared with the measured values.

== Produce a good hydrological simulation <sec-good-simulation>

#source-note(<shetran-good-simulation>, part: "section")[The guide describes the personal experience of its author from over 20 years of hydrological simulations.]

The following steps are one way to a good hydrological simulation. Other modellers will have different ideas. The techniques are similar for any model.

=== Step 1: look at the data, do not simulate

Before any simulation, the data for rainfall, potential evaporation (PE) and discharge must be consistent and of good quality. The time series must not have missing values.

Plot the data first. A spreadsheet is suitable, but there are many other ways. For hourly rainfall (mm/h), PE (mm/h) and discharge (m#super[3]/s):

- Put the data in adjacent columns, with the date and time (`dd/mm/yyyy hh:mm`) in the first column.
- Convert the discharge to mm/h: value #sym.times 3600 #sym.times 1000 / area in m#super[2].
- Plot the time series of rainfall, PE and discharge. This should show any spurious or missing values.
- Look at some major events and compare rainfall and discharge. What is the time lag? Is the recession steep or gentle?
- Plot monthly and annual values of rainfall, PE and discharge, for example with the functions "Month" and "Year" and pivot tables. Do the monthly values follow the expected trends in the catchment?
- Look at the annual and monthly runoff ratios. Are they about right? Are any greater than 1?

If there are enough data, select two periods, one for calibration and one for validation.

=== Step 2: set up a basic simulation

Keep it simple. The model needs a DEM and a mask of the catchment in ASCII format, created with a GIS. The author of the guide sets up the basic simulation with the SHETRAN GUI (@ch-gui), which creates a river network automatically and writes the standard input files.
At this stage use a single soil category and a single vegetation type, the dominant ones.

Compare the measured and the simulated discharge. Are the results sensible? If, for example, the simulated discharge is always much too small, the timestep of the PE data may be wrong.

From here on the author uses the standard version of SHETRAN, although most of the following analysis can be done equally easily in the GUI.

=== Step 3: check the mass balance

The first calibration is to get the annual mass balance right. Plot the simulated and measured discharge by month and year as in step 1. The simulated mass balance is also in the file `output_CATCHMENT_mb.txt`.

The important parameter here is the ratio of actual to potential evaporation (AE/PE) of the vegetation type. If the simulated discharge is too large, more evaporation is needed, so the AE/PE ratio must be increased.

=== Step 4: calibrate the important parameters

- Keep a list of the changes to the parameters, the changes in the simulated discharge and the results.
- Change only one parameter at a time. It is very tempting to change more, but then the changes in the discharge are very difficult to understand.
- To start with, change the parameter by more than you think. For example, do not increase the saturated conductivity by a factor of 2 but by a factor of 10. If the new value is too high, reduce it in the next simulation to a sensible value.

Besides the AE/PE ratio (step 3), the most important parameters are:

/ Soil depths: Deeper soils generally have more storage and larger subsurface flows (transmissivity). They therefore give a larger base flow and smaller peak flows at the outlet. In the GUI each soil category can have up to 3 soil types.
/ Saturated hydraulic conductivity: A higher conductivity increases the base flow at the outlet. As a result the available storage increases too, which reduces the peak flows.
/ Strickler coefficient for overland flow: It is the inverse of Manning's resistance. A higher value increases the speed of overland flow and therefore the peak discharges.

Changing these gives a good understanding of how the catchment responds. The parameters do not act independently. For example, a higher saturated conductivity makes the soil drier and so reduces the transpiration, and the AE/PE ratio may have to be increased.

Do not look only at the simulated discharge at the outlet. If that is all that is of interest, a simpler conceptual model is probably the better choice. The point of a physically based, spatially distributed model such as SHETRAN is the information on what happens within the catchment.
Look, for example, at soil moistures, water table depths and depths of surface water (`theta`, `ph_depth` and `srf_dep` in the visualisation plan).

=== Step 5: add complexity

When the measured and simulated discharges agree well, add complexity. This includes the distribution of vegetation, the distribution of soil categories, long simulations and uncertainty bounds.

=== Step 6: automatic calibration

Automatic calibration is suitable for the fine tuning of parameters between well-defined bounds. It does not show what happens within the catchment, and it can often give "the right results for the wrong reason".

It is not a standard procedure in the GUI. It has been done with programs that change either the standard input files or the XML file of the GUI.
