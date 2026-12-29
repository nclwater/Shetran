#import "../../../manual_common/boxes.typ": changelog
#import "../../../manual_common/records.typ": *
#import "../../../manual_common/links.typ": manual-ref

== Sediment Transport Component <sec-sediment>

The sediment input parameters are organized into groups:

#grid(
  columns: 2, column-gutter: 1cm, row-gutter: 6pt, align: (center, left),
  [#line-ref("SY01")-#line-ref("SY02", shown: "02")], [preliminary parameters],
  [#line-ref("SY11")-#line-ref("SY12", shown: "12")], [static variables],
  [#line-ref("SY21")-#line-ref("SY24", shown: "24")], [sediment soil and vegetation properties],
  [#line-ref("SY31")-#line-ref("SY32", shown: "32")], [channel element properties],
  [#line-ref("SY41")-#line-ref("SY43", shown: "43")], [hillslope element properties],
  [#line-ref("SY51")-#line-ref("SY53", shown: "53")], [initial parameter values for all elements],
  [#line-ref("SY61")-#line-ref("SY64", shown: "64")], [boundary conditions],
)

/ Format: A description of the format in which the data should be entered is given in @app-data-formats

/ Description: Note that any quantities described in this section as sediment concentrations are dimensionless. See #manual-ref("theory", "sec-sediment-concentration") for further clarification

#record(":SY01", format: "C80", variable: [])[Title of sediment simulation]
#record(":SY02", format: "C8", variable: [])[Version of sediment code being used]

#record(":SY11",
  row(format: "I", variable: [NSED])[Number of sediment size groups],
  row(variable: [ISGSED])[Flag for overland flow transport equation selection],
  row(variable: [ISTEC])[Flag for shear stress formula selection],
  row(variable: [ISSYOK])[Check water interface data every ISSYOK water flow timesteps],
  row(variable: [NEPS])[Number of SY timesteps per water flow timestep],
  row(variable: [ISACKW], only-if: [NLF \> 0])[Flag for channel flow transport equation selection],
  row(variable: [ISUSED], only-if: [NLF \> 0])[Flag for non-fine sediment velocity in channel selection],
  row(variable: [NFINE], only-if: [NLF \> 0])[Number of fine sediment size groups],
)
#record(":SY12",
  row(format: "F", variable: [FPCRIT])[Upper limit in mobile sediment concentration],
  row(variable: [DLSMAX])[Threshold depth of loose sediment above which erosion is zero (m)],
  row(variable: [ALPHA], only-if: [NLF \> 0])[Ratio of settling to re-suspension critical shear stress for fines],
  row(variable: [CONCOB], only-if: [NLF \> 0])[Mobile sediment concentration threshold for over bank flow],
  row(variable: [DCBEDO], only-if: [NLF \> 0])[Maximum thickness of top layer of bed sediment (m)],
  row(variable: [FBIC], only-if: [NLF \> 0])[Fines bed sediment fraction above which there is no infiltration],
  row(variable: [FICRIT], only-if: [NLF \> 0])[Mobile fine sediment concentration threshold for infiltration],
)

#record(":SY21", format: "F", variable: [(DRSED(sed),sed=1,NSED)])[Particle diameters representing each sediment size group (m)]

#record(":SY22",
  row(format: "F", variable: [(GKR(soil),])[Raindrop and drip soil erodibility coefficient (J#super[-1])],
  row(variable: [GKF(soil)])[Overland flow soil erodibility (kg m#super[-2] s#super[-1])],
  row(variable: [RHOSO(soil)])[Bulk dry soil density (kg m#super[-3])],
  row(variable: [FPCLAY(soil)])[Fractional clay content of soil],
  row(variable: [BKB(soil),soil=1 to NS)])[Channel bank erodibility coefficient (kg m#super[-2] s#super[-1])],
)

#record(":SY23", format: "F", variable: [((SOSDFN(soil,sed), sed=1,NSED), soil=1,NS)])[Fraction by mass of sediment in each particle size group]

#record(":SY24",
  row(format: "F", variable: [(XDRIP(veg),])[Average height that drips fall from canopy to ground (m)],
  row(variable: [DRDRIP(veg)])[Average diameter of drips falling from canopy (m)],
  row(variable: [FDRIP(veg),veg=1 to NV)])[Fraction of drainage from canopy that falls as drips],
)

#record(":SY31", format: "I", variable: [(NTSOBK(link),link=1,NLF)], only-if: [NLF \> 0])[Bank soil type]

#record(":SY32", format: "F", variable: [(PBSED(link),link=1,NLF)], only-if: [NLF \> 0])[Porosity of bed sediment]

#record(":SY41", format: "FC", variable: [(FCG(iel),iel=NLF+1,NEL)])[Ground cover fraction]

#record(":SY42", format: "FC", variable: [(FCROCK(iel),iel=NLF+1, NEL)])[Rock cover fraction]

#record(":SY43", format: "FC", variable: [(PLS(iel),iel=NLF+1,NEL)])[Porosity of loose sediment]

#record(":SY51", format: "FA", variable: [(DLS(iel),iel=1,NEL)])[Initial depth of loose/bed sediment (m)]

#record(":SY52", format: "FA", variable: [((FBETA(iel,sed),iel=1,NEL),sed=1,NSED)])[Initial fraction of loose/bed sediment in each size group]

#record(":SY53", format: "FA", variable: [((FDEL(iel,sed),iel=1,NEL), sed=1,NSED)])[Initial concentration of sediment carried by the flow]

#record(":SY61", format: "I", variable: [(NSYB, \ NSYC(type),type=1,4)])[Number of elements with sediment inflow \ Number of categories for each boundary type]

#record(":SY62", format: "I", variable: [((NSYBCD(bel,i),i=1,3), bel=1,NSYB)], only-if: [NSYB\>0])[Integer data defining each sediment boundary element]

#record(":SY63", format: "F", variable: [((GBC(sed,cat),sed=1,NSED), \ Cat=1,NSYC(1))], only-if: [NSYC(1)\>0 \ & NSYB\>0])[Particulate inflow rate for each size group \ For each steady flow flux category]

#record(":SY64", format: "F", variable: [((ABC(sed,cat),BBC(sed,cat), \ sed=1,NSED),cat=1,NSYC(3))], only-if: [NSYC(3)\>0 \ & NSYB\>0])[Steady sediment rating curve coefficient ABC ( (m#super[3]s#super[-1])#super[1-BBC]) \ Steady sediment rating curve coefficient BBC]

#block(above: 1.6em, sticky: true, strong[Notes:])

/ NSED: This integer should be in the range 1 to (NFINE+6).
  However, the upper limit is actually defined by the array sizes used.

/ ISGSED: Enter 0 to instruct SHETRAN to use the Yalin formula to calculate the overland flow sediment transport capacity, or 1 for the Engelund-Hansen formula. (Any other value gives rise to a transport capacity of zero).

  Note a) both formulae were derived for noncohesive sediment transport in channels, and their appropriateness for overland flow is in question, especially during rainfall when they are expected to under-predict concentrations, & b) both formulae are bounded by FPCRIT (see below).

/ ISTEC: Enter 1 to instruct SHETRAN to use a simple formulae based on fractional clay content to calculate critical shear stress for flow erosion, or any other number for the Shields formula.

/ ISSYOK: The first check is on the first non-initialization call to the SY component.
  Values less than 1 give no checking

/ ISACKW: Enter 0 to instruct SHETRAN to use the Engelund-Hansen formula to calculate channel flow sediment transport capacity, 1 for Ackers-White, or 2 for Ackers-White-Day.
  Note a) all of these formulae apply to non-fines (noncohesive sediment) only and b) the formulae are limited by FPCRIT.

/ ISUSED: Enter 0 to instruct SHETRAN to set non-fines sediment velocity equal to water flow speed, or 1 to calculate it as less than the water flow speed depending on shear stress.
  Note that fine particles always travel at the speed of the water.

/ NFINE: NFINE is strictly 0 or 1.
  It must be 0 if NSED is 1.
  If NFINE is 1, then the smallest sediment size fraction is treated as fine material.

  The transport calculations applied to the fine material are assumed to be appropriate for sediment particles with a diameter of less than 0.25mm.
  Therefore, if the smallest size fraction is greater than this, NFINE should be set to 0, otherwise NFINE should be set to 1.
  There should be only one sediment size group with a diameter of less than 0.25mm.

  Fines are treated differently from non-fines in the following ways.
  First the concentration capacity of fines in channels is given by FDEL=FPCRIT (a smaller value is calculated for non-fines).
  Second, the speed of fines in channels is always equal to water speed (non-fines may be slower, see ISUSED).
  Third, fine material may infiltrate into the channel bed after it settles (from upper loose sediment later to lower), and fourth, fines, once settled, may be protected from re-suspension once settled by being armoured by non-fines.

/ FPCRIT: This limiting concentration is a non-dimensional number (see #manual-ref("theory", "sec-sediment-concentration")).
  It has two separate functions.

  First, in every channel link element FPCRIT is the maximum sediment concentration that can be carried by the flow in each and every separate sediment size group.
  It is the only limit for fine material, and provides an upper limit on the capacity concentration of non-fine material, as calculated by the Ackers-White or Engelund-Hansen equations.

  Second, FPCRIT is the maximum total sediment concentration (the sum over sediment size groups) that can be carried by overland flow.
  There is no real reason why this second function should be connected to the first function, however, it is expected that the overland-transport capacity equations will usually predict lower concentrations than FPCRIT.

/ DLSMAX: If the depth of loose sediment that builds up on the hillslope reaches DLSMAX meters, then the soil underneath is assumed to be protected and no further erosion takes place.

/ DCBEDO: Interaction between the top and bottom bed sediment layers in channels is controlled by DCBEDO. If the depth of sediment deposited on the top layer is greater than DCBEDO, the excess sediment is forced into the bottom bed sediment layer.
  If some of the top layer of bed sediment is washed away, leaving a depth less than DCBEDO, then the bottom layer sediment will be transferred to the top layer up to a depth of DCBEDO provided there is enough available.

  Note a) where there is significant deposition of sediment in a channel link element, sediment concentration will be very sensitive to DCBEDO, and b) DCBEDO determines the depth of sediment available for suspension within one timestep, making simulation results dependent on the timestep length.

/ DRSED: This should be a list of representative sediment diameters (in meters) for each sediment size group.
  The list should be in increasing order beginning with a maximum of one diameter representing fine material.

/ RHOSO: This should be set to equal (1-THSAT)\*ρ#sub[sed], where ρ#sub[sed] is the density of the sediment particles, usually 2650 kg m#super[-3], and THSAT is the saturated soil moisture content and is specified by the user in the VS data file (line #line-ref(":VS05")).
  There is a general note about the densities used by the sediment code in #manual-ref("theory", "sec-sediment-concentration").

/ FPCLAY: This parameter is not used if the critical shear stress is calculated using the Shields formula.

/ SOSDFN: This represents the composition of soil before it is eroded.
  It should be a list of NSED numbers, some of which can be 0.0.
  The first number is the fraction by mass of soil in the smallest size group, the last is the fraction in the largest size group, and the sum of the numbers in each row should be 1.0. Each fraction should correspond to a representative sediment particle diameter given for DRSED.

/ DRDRIP: Note that all values of DRDRIP must be non-zero, even for a vegetation type representing bare soil or rock.

/ PBSED: This number is of relevance to all the sediment in the channel link elements, since sediment in suspension is quantified by the volume it would occupy were it to settle on the bed such that its porosity was PBSED.

/ #line-ref("SY52"): Initial composition of loose soil or bed sediment in each size group.
  If the initial depth of loose soil /bed sediment is greater than zero the simulation is very sensitive to the initial faction of loose soil / bed sediment in each size group.
  For grid elements it is generally better (unless additional information is know) to set either the initial depth of loose sediment to be zero or set the initial fraction in each size group to be the same as the soil.
  Setting NCAT equal to –1 here will set the initial sediment size distribution of loose/bed sediment to be the same as that for soil (see SOSDFN) throughout the catchment.

/ #line-ref("SY62")-#line-ref("SY64", shown: "64"): The sediment boundary condition routines have not yet been implemented. The program stops with error 1077 if a boundary is not of type 1 with zero fluxes.

#changelog(
  ("f4e8e26", "2026-12-23", [Sediment boundary that would be ignored: error 1077]),
)
