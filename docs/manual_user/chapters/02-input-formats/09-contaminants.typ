#import "../../../manual_common/records.typ": *

== Contaminant Migration Components <sec-contaminants>

#record(":CM1",
  row()[Title for contaminant simulation],
  row(format: "C80")[TITLE],
)

#record(":CM3",
  row()[Number of contaminants],
  row(format: "I")[NCON],
)

#record(":CM5",
  row()[Flux boundary condition at base of columns?],
  row(format: "L")[ISFLXB],
)

#record(":CM7",
  row()[Default cell number at base of columns],
  row(format: "I", notes: [If NCED=-1, the default cell number at base of columns is set to cell number at base of modelled region (NLYRBT(IEL,1))])[NCED],
)

#record(":CM9",
  row()[Number of columns where bottom cell number is not default value],
  row(format: "I")[NCLBND],
)

#record(":CM11",
  row()[Numbers and bottom cell numbers for those columns],
  row(format: "I", repeat: [NCLBND (#line-ref("CM9"))], only-if: [NCLBND \> 0])[NCL, NCOLMB(NCL)],
)

#record(":CM13",
  row()[Non-linear adsorption?],
  row(format: "L")[ISADNL],
)

#record(":CM15",
  row(notes: [Depth below river bed of the base of this layer; must be greater than 0])[Depth of bed surface layer (d#sub[bs])],
  row(format: "F")[DBS],
)

#record(":CM17",
  row(notes: [Depth below river bed of the base of this layer, which must be greater than 2 · DBS plus the initial depth of loose sediment on the bed (#line-ref("SY51")). The program subtracts DBS twice, so the calculated deep layer is thinner than specified. DBDI = 2 · DBS leads to a division by zero; with other values that are too small, the thickness and the size fractions of the deep layer can be wrong. The program does not check this])[Depth of bed deep layer (d#sub[bd])],
  row(format: "F")[DBDI],
)

#record(":CM19",
  row(notes: [At least NCON (#line-ref("CM3")). Maximum of 3 allowed (NCONEE, @tab-array-sizes).])[Number of contaminants for which there are property data],
  row(format: "I")[NCONCM],
)

#record(":CM21",
  row()[Number of soil types for which there are contaminant data],
  row(format: "I")[NSCM],
)

#record(":CM23",
  row()[Number of sediment sizes for which there are contaminant data],
  row(format: "I")[NSEDCM],
)

#loop-start[Start of Loop over each contaminant (NCONCM); lines #line-ref("CM25")-#line-ref("CM26")]

#record(":CM25",
  row()[Is the contaminant spatially variable],
  row(format: "L")[ISCNSV],
)

#record(":CM26",
  row(only-if: [If ISCNSV = FALSE])[Initial concentration throughout catchment],
  row(format: "F")[CCAPIN],
)

#record(":CM26a",
  row(only-if: [If ISCNSV = TRUE])[Initial concentration in each link],
  row(format: "F")[CCAPIN],
)

#record(":CM26b",
  row(only-if: [If ISCNSV = TRUE])[Number of category types for grid elements],
  row(format: "I")[NCAT],
)

#record(":CM26c",
  row(only-if: [If ISCNSV = TRUE])[Category Type for each grid element],
  row(format: "IG")[NCATTY],
)

#record(":CM26d",
  row(repeat: [NCAT], only-if: [If ISCNSV = TRUE], notes: [The entire depth - concentration information is read in one category at a time before the next category is read])[Number of values in the depth – concentration table],
  row(format: "I", repeat: [NCAT])[NTAB],
)

#record(":CM26e",
  row(repeat: [NCAT], only-if: [If ISCNSV = TRUE])[Pairs of values of depth and concentration],
  row(format: "F", repeat: [NCAT])[(DTAB(JTAB),CTAB(JTAB), JTAB=1,NTAB)],
)

#loop-end[End of Loop over each contaminant (NCONCM); lines #line-ref("CM25")-#line-ref("CM26")]

#record(":CM27",
  row()[Concentrations in rainfall (C#sub[I])],
  row(format: "F")[(CCAPI(JCONT), JCONT=1, NCONCM)],
)

#record(":CM29",
  row()[Number of columns which receive flow from outside catchment],
  row(format: "I")[NFEX],
)

#record(":CM31",
  row()[Numbers of those columns, and concentrations in the flows],
  row(format: "F", repeat: [NFEX (#line-ref("CM29"))], only-if: [NFEX \> 0], notes: [NCL=NINT(FNCL); NINT is a FORTRAN77 intrinsic function])[(FNCL, (CCAPE(NCL,JCONT), JCONT=1, NCONCM))],
)

#record(":CM33",
  row()[Default concentration at or convected into bases of columns (C#sub[b] or C#sub[R])],
  row(format: "F", notes: [If ISFLXB=.TRUE. array DUMMY(1:NCONCM) is copied to array CCAPR(NCL, 1:NCONCM) for NCL=NLF+1 to NEL; otherwise the array CCAPB is used in place of CCAPR.])[(DUMMY(JCONT), JCONT=1, NCONCM)],
)

#record(":CM35",
  row()[Number of columns where base concentration is not default value],
  row(format: "I")[NCBC],
)

#record(":CM37",
  row(notes: [Reads into variable CCAPB or CCAPR corresponding to C#sub[b] or C#sub[R] (see line #line-ref("CM33")). \ NCL=NINT(FNCL); NINT is a FORTRAN77 intrinsic function])[Numbers and concentrations for those columns],
  row(format: "F", repeat: [NCBC (#line-ref("CM35"))], only-if: [NCBC \> 0])[(FNCL, (CCAPB{or R} (NCL,JCONT), JCONT=1, NCONCM))],
)

#record(":CM39",
  row()[Rate of dry deposition, for each contaminant (i#sub[f])],
  row(format: "F")[(IIICF(JCONT), JCONT=1, NCONCM)],
)

#record(":CM41",
  row()[Three size fractions for each soil (used only if sediment component is not included in the simulation)],
  row(format: "F", repeat: [NSCM (#line-ref("CM21"))], notes: [JSOIL=NINT(FJSOIL); NINT is a FORTRAN77 intrinsic function])[(FJSOIL, (SOFN(JSOIL,JFN), JFN=1, 3))],
)

#record(":CM43",
  row()[Freundlich isotherm power constant, for each contaminant (n)],
  row(format: "F")[(GNN(JCONT), JCONT=1, NCONCM)],
)

#record(":CM45",
  row()[Chemical decay constant, for each contaminant (λ#sub[0])],
  row(format: "F")[(GGLMSO(JCONT), JCONT=1, NCONCM)],
)

#record(":CM47",
  row()[Coefficients for exchange between bed layers for each contaminant (α#sub[bd])],
  row(format: "F")[(ALPHBD(JCONT), JCONT=1, NCONCM)],
)

#record(":CM49",
  row()[Coefficients for exchange between water and bed, for each contaminant (α#sub[bs])],
  row(format: "F")[(ALPHBS(JCONT), JCONT=1, NCONCM)],
)

#record(":CM51",
  row()[Reference Kd for each particle size, for each contaminant (kd\##sub[1])],
  row(format: "F", repeat: [NCONCM (#line-ref("CM19"))], notes: [JCONT=NINT(FJCONT); NINT is a FORTRAN77 intrinsic function])[(FJCONT, (KDDLS(JSEDS,JCONT), JSEDS=1, NSEDCM))],
)

#record(":CM53",
  row()[Coefficients for exchange between soil regions, for each contaminant (α#sub[0])],
  row(format: "F", repeat: [NCONCM (#line-ref("CM19"))], notes: [JCONT=NINT(FJCONT); NINT is a FORTRAN77 intrinsic function])[(FJCONT, (ALPHA(JSOIL,JCONT), JSOIL=1, NSCM))],
)

#record(":CM55",
  row()[Fraction of adsorption sites in dynamic region, for each contaminant (f)],
  row(format: "F", repeat: [NCONCM (#line-ref("CM19"))], notes: [JCONT=NINT(FJCONT); NINT is a FORTRAN77 intrinsic function])[(FJCONT, (FADS(JSOIL,JCONT), JSOIL=1, NSCM))],
)

#record(":CM57",
  row(notes: [Read in but has no effect in the current version: the program uses 0.5])[Fraction of pore water in dynamic region, for each soil (φ)],
  row(format: "F")[(PHIDAT(JSOIL), JSOIL=1, NSCM)],
)

#record(":CM59",
  row(notes: [Read in but has no effect in the current version])[Diffusion coefficient, for each contaminant],
  row(format: "F")[(DIFDAT(JCONT), JCONT=1, NCONCM)],
)

#record(":CM61",
  row(notes: [Read in but has no effect in the current version: the program uses a dispersion coefficient of 3·10#super[-8] m#super[2] s#super[-1]])[Dispersivity for each contaminant, and each soil type],
  row(format: "F", repeat: [NCONCM (#line-ref("CM19"))], notes: [JCONT=NINT(FJCONT); NINT is a FORTRAN77 intrinsic function])[(FJCONT, (DISPDT(JSOIL, JCONT), JSOIL=1, NSCM))],
)
