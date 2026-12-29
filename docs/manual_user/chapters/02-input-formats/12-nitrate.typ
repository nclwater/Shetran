#import "../../../manual_common/boxes.typ": changelog
#import "../../../manual_common/records.typ": *

== Nitrate Component <sec-nitrate>

=== Nitrogen and Carbon Data

The depth tables in this file can have up to 10 pairs of values for each of up to 9 categories.
The first depth must be zero and the depths must increase.
#v(6pt)

#record(":MN01",
  row()[Title for nitrate component],
  row(format: "C80")[TITLE],
)

#record(":MN11",
  row()[Decomposition parameters for ammonium immobilisation, plant uptake of ammonium, immobilisation of nitrate and plant uptake of nitrate],
  row(format: "F")[KUAMM, KPLAMM, KUNIT, KPLNIT],
)

#record(":MN12",
  row()[Organic matter efficiency fraction and humification fraction and carbon to nitrogen ratio in the biomass and humus],
  row(format: "F")[FE, FH, CNRBIO, CNRHUM],
)

#record(":MN13",
  row()[Dry and wet deposition rates of ammonium and nitrate (DDR=kg N m#super[-2] sec#super[-1], WDR=kg N mm#super[-1])],
  row(format: "F")[AMMDDR, AMMWDR, NITDDR, NITWDR],
)

#record(":MN14",
  row()[Reference Contaminant Concentration (kg m#super[-3]).],
  row(format: "F", notes: [The MNCREF value is usually set to 0.01 (i.e a concentration of 1 has a value of 0.01 kg m#super[-3] = 10 mg/l)])[MNCREF],
)

#record(":MN15a",
  row()[Number of category types for grid elements for decomposition of humus (KHUM)],
  row(format: "I")[NCAT],
)

#record(":MN15b",
  row()[Category Type for each grid element for KHUM],
  row(format: "IG")[NCATTY],
)

#record(":MN16a",
  row(repeat: [NCAT], notes: [The entire depth - concentration information is read in one category at a time before the next category is read])[Number of values in the depth – decomposition table],
  row(format: "I", repeat: [NCAT])[NTAB],
)

#record(":MN16b",
  row(repeat: [NCAT])[Pairs of values of depth and decomposition],
  row(format: "F", repeat: [NCAT])[(KHDPTH(JTAB),KHCONC(JTAB), JTAB=1,NTAB)],
)

#record(":MN17a",
  row()[Number of category types for grid elements for decomposition of litter (KLIT)],
  row(format: "I")[NCAT],
)

#record(":MN17b",
  row()[Category Type for each grid element for KLIT],
  row(format: "IG")[NCATTY],
)

#record(":MN18a",
  row(repeat: [NCAT], notes: [The entire depth - concentration information is read in one category at a time before the next category is read])[Number of values in the depth – decomposition table],
  row(format: "I", repeat: [NCAT])[NTAB],
)

#record(":MN18b",
  row(repeat: [NCAT])[Pairs of values of depth and decomposition],
  row(format: "F", repeat: [NCAT])[(KLDPTH(JTAB),KLCONC(JTAB), JTAB=1,NTAB)],
)

#record(":MN19a",
  row()[Number of category types for grid elements for decomposition of manure (KMAN)],
  row(format: "I")[NCAT],
)

#record(":MN19b",
  row()[Category Type for each grid element for KMAN],
  row(format: "IG")[NCATTY],
)

#record(":MN20a",
  row(repeat: [NCAT], notes: [The entire depth - concentration information is read in one category at a time before the next category is read])[Number of values in the depth – decomposition table],
  row(format: "I", repeat: [NCAT])[NTAB],
)

#record(":MN20b",
  row(repeat: [NCAT])[Pairs of values of depth and decomposition],
  row(format: "F", repeat: [NCAT])[(KMDPTH(JTAB),KMCONC(JTAB), JTAB=1,NTAB)],
)

#record(":MN21a",
  row()[Number of category types for grid elements for nitrification (KNIT)],
  row(format: "I")[NCAT],
)

#record(":MN21b",
  row()[Category Type for each grid element for KNIT],
  row(format: "IG")[NCATTY],
)

#record(":MN22a",
  row(repeat: [NCAT], notes: [The entire depth - concentration information is read in one category at a time before the next category is read])[Number of values in the depth – decomposition table],
  row(format: "I", repeat: [NCAT])[NTAB],
)

#record(":MN22b",
  row(repeat: [NCAT])[Pairs of values of depth and decomposition],
  row(format: "F", repeat: [NCAT])[(KNDPTH(JTAB),KNCONC(JTAB), JTAB=1,NTAB)],
)

#record(":MN23a",
  row()[Number of category types for grid elements for ammonia volatilization (KVOL)],
  row(format: "I")[NCAT],
)

#record(":MN23b",
  row()[Category Type for each grid element for KVOL],
  row(format: "IG")[NCATTY],
)

#record(":MN24a",
  row(repeat: [NCAT], notes: [The entire depth - concentration information is read in one category at a time before the next category is read])[Number of values in the depth – decomposition table],
  row(format: "I", repeat: [NCAT])[NTAB],
)

#record(":MN24b",
  row(repeat: [NCAT])[Pairs of values of depth and decomposition],
  row(format: "F", repeat: [NCAT])[(KVDPTH(JTAB),KVCONC(JTAB), JTAB=1,NTAB)],
)

#record(":MN25a",
  row()[Number of category types for grid elements for denitrification parameter 1 (KD1)],
  row(format: "I")[NCAT],
)

#record(":MN25b",
  row()[Category Type for each grid element for KD1],
  row(format: "IG")[NCATTY],
)

#record(":MN26a",
  row(repeat: [NCAT], notes: [The entire depth - concentration information is read in one category at a time before the next category is read])[Number of values in the depth – decomposition table],
  row(format: "I", repeat: [NCAT])[NTAB],
)

#record(":MN26b",
  row(repeat: [NCAT])[Pairs of values of depth and decomposition],
  row(format: "F", repeat: [NCAT])[(KD1DTH(JTAB),KD1CNC(JTAB), JTAB=1,NTAB)],
)

#record(":MN27a",
  row()[Number of category types for grid elements for denitrification parameter 2 (KD2)],
  row(format: "I")[NCAT],
)

#record(":MN27b",
  row()[Category Type for each grid element for KD2],
  row(format: "IG")[NCATTY],
)

#record(":MN28a",
  row(repeat: [NCAT], notes: [The entire depth - concentration information is read in one category at a time before the next category is read])[Number of values in the depth – decomposition table],
  row(format: "I", repeat: [NCAT])[NTAB],
)

#record(":MN28b",
  row(repeat: [NCAT])[Pairs of values of depth and decomposition],
  row(format: "F", repeat: [NCAT])[(KD2DTH(JTAB),KD2CNC(JTAB), JTAB=1,NTAB)],
)

#record(":MN30",
  row()[Kd factor for ammonium adsorption],
  row(format: "F")[KDDSOL (JSOIL), JSOIL=1, NS],
)

#record(":MN31",
  row()[n power for ammonium adsorption isotherm],
  row(format: "F")[GNN],
)

#record(":MN35",
  row()[For environmental reduction factor for temperature is a q10 function being used],
  row(format: "L")[ISQ10],
)

#record(":MN35a",
  row(only-if: [If ISQ10 = TRUE])[Q10 function for mineralisation and nitrification],
  row(format: "F")[Q10M, Q10N],
)

#record(":MN40",
  row()[Is the initial conditions for carbon a decay function parameter],
  row(format: "L")[ISICCD],
)

#record(":MN41",
  row(only-if: [If ISICCD = TRUE])[Total carbon concentration at the ground surface],
  row(format: "FC")[CTOTTP(iel),iel=NLF+1,NEL],
)

#record(":MN42",
  row(only-if: [If ISICCD = TRUE])[Depth at which carbon conc. reduced by half],
  row(format: "FC")[DCHLF(iel),iel=NLF+1,NEL],
)

#record(":MN43a",
  row(only-if: [If ISICCD = FALSE])[Number of category types for Initial Carbon Concentrations],
  row(format: "I")[NCAT],
)

#record(":MN43b",
  row(only-if: [If ISICCD = FALSE])[Category Type for each grid element for initial carbon],
  row(format: "IG")[NCATTY],
)

#record(":MN44a",
  row(repeat: [NCAT], only-if: [If ISICCD = FALSE], notes: [The entire depth - concentration information is read in one category at a time before the next category is read])[Number of values in the depth – carbon table],
  row(format: "I", repeat: [NCAT])[NTAB],
)

#record(":MN44b",
  row(repeat: [NCAT], only-if: [If ISICCD = FALSE])[Pairs of values of depth and decomposition],
  row(format: "F", repeat: [NCAT])[(CDPTH(JTAB),CCONC(JTAB), JTAB=1,NTAB)],
)

#record(":MN45",
  row()[Proportion of the carbon that is within the litter pool],
  row(format: "F")[CLITFR],
)

#record(":MN46",
  row()[Carbon to nitrogen ratio of the litter],
  row(format: "F")[CNRLIT],
)

#record(":MN50",
  row()[Is the initial conditions for ammonium a decay function parameter],
  row(format: "L")[ISIAMD],
)

#record(":MN51",
  row(only-if: [If ISIAMD = TRUE])[Total ammonium concentration at the ground surface],
  row(format: "FC")[NAMTOP(iel),iel=NLF+1,NEL],
)

#record(":MN52",
  row(only-if: [If ISIAMD = TRUE])[Depth at which ammonium conc. reduced by half],
  row(format: "FC")[DAMHLF(iel),iel=NLF+1,NEL],
)

#record(":MN53a",
  row(only-if: [If ISIAMD = FALSE])[Number of category types for initial ammonium concentrations],
  row(format: "I")[NCAT],
)

#record(":MN53b",
  row(only-if: [If ISIAMD = FALSE])[Category Type for each grid element for initial ammonium],
  row(format: "IG")[NCATTY],
)

#record(":MN54a",
  row(repeat: [NCAT], only-if: [If ISIAMD = FALSE], notes: [The entire depth - concentration information is read in one category at a time before the next category is read])[Number of values in the depth – ammonium table],
  row(format: "I", repeat: [NCAT])[NTAB],
)

#record(":MN54b",
  row(repeat: [NCAT], only-if: [If ISIAMD = FALSE])[Pairs of values of depth and decomposition],
  row(format: "F", repeat: [NCAT])[(NADPTH(JTAB),NACONC(JTAB), JTAB=1,NTAB)],
)

#record(":MN60",
  row()[Cell number below which no decomposition occurs],
  row(format: "I")[NBOTCE],
)

=== Time of the external inputs <sec-nitrate-additions>

This applies to the external carbon and nitrogen inputs below.

- An input is applied in the timestep that contains its time, including the minutes. There can be several inputs in one timestep.
- Inputs before the start of the nitrate simulation are skipped, with warning 1079. This start is the date of the contaminants in #line-ref("FR7d"), or the start of the simulation if that is later. The initial carbon and nitrogen should contain them.

#changelog(
  ("7ffa3f4", "2026-12-23", [Minutes are used, several inputs in one timestep are possible, earlier inputs are skipped]),
)

=== External Carbon Inputs

#between[The following are repeated for each external carbon (which includes organic nitrogen) input. The file must end with one more line #line-ref("MNFC01") and a time after the end of the simulation. For the time at which an input is applied see @sec-nitrate-additions.]

#record(":MNFC01",
  row()[Time for Carbon Inputs],
  row(format: "I")[Year, month ,day, hour, minute],
)

#record(":MNFC11",
  row()[Total Carbon additions (kg C m#super[-2])],
  row(format: "FC")[CTOT(iel),iel=NLF+1,NEL],
)

#record(":MNFC21",
  row()[Total depth addition is banded over (m)],
  row(format: "FC")[CDPTHB(iel),iel=NLF+1,NEL],
)

#record(":MNFC31",
  row()[Carbon Litter Fraction],
  row(format: "FC")[CLTFCT (iel),iel=NLF+1,NEL],
)

#record(":MNFC32",
  row()[Carbon/nitrogen ratio of litter],
  row(format: "FC")[CNRLIT (iel),iel=NLF+1,NEL],
)

#record(":MNFC41",
  row()[Carbon Manure Fraction],
  row(format: "FC")[CMNFCT (iel),iel=NLF+1,NEL],
)

#record(":MNFC42",
  row()[Carbon/nitrogen ratio of manure],
  row(format: "FC")[CNRMAN (iel),iel=NLF+1,NEL],
)

=== External Nitrogen Inputs

#between[The following are repeated for each external inorganic nitrogen (fertilizer) input. The file must end with one more line #line-ref("MNFN01") and a time after the end of the simulation. For the time at which an input is applied see @sec-nitrate-additions.]

#record(":MNFN01",
  row()[Time for Fertilizer Inputs],
  row(format: "I")[Year, month ,day, hour, minute],
)

#record(":MNFN11",
  row()[Total Nitrogen additions (kg N m#super[-2])],
  row(format: "FC")[NTOT(iel),iel=NLF+1,NEL],
)

#record(":MNFN21",
  row()[Total depth addition is banded over (m)],
  row(format: "FC")[NDPTHB(iel),iel=NLF+1,NEL],
)

#record(":MNFN31",
  row()[Nitrogen ammonium fraction(remainder is nitrate)],
  row(format: "FC")[NAMFCT (iel),iel=NLF+1,NEL],
)

=== Nitrogen Plant Uptake Parameters

#record(":MNP1",
  row()[Title],
  row(format: "C")[Input file title],
)

#record(":MNP10",
  row(repeat: [NV])[Number of data values for each plant type (at most 30, otherwise error 1076)],
  row(format: "I")[IVAL],
)

#record(":MNP11",
  row(repeat: [NV], notes: [One table for each vegetation type. It does not repeat every year. After the last time in the table the last value is kept, so there is no more uptake; if this is before the end of the simulation, there is a warning (1075).])[Pairs of values of density function and times(days from the start of the simulation)],
  row(format: "F")[CDI(JTAB),CDIT(JTAB) JTAB=1,IVAL],
)

#changelog(
  ("68c9464", "2026-12-23", [More than 30 values: error 1076]),
  ("ad08e39", "2026-12-23", [Each vegetation type has its own table]),
  ("499ff18", "2026-12-23", [The last value is kept; warning 1075]),
)
