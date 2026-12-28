= Data File Formats for the Sediment and Contaminant Transport Components <app-data-formats>

This appendix defines certain generic formats used in the specification of input data files for the sediment and contaminant transport components of SHETRAN.
The definitions should be interpreted within the context of FORTRAN 77 (ANSI X3.9-1978).

Each format corresponds to a sequence of formatted records within a data file.
The first record of each format is always a title (or header).
On input the contents of this record are transferred to a character variable of length 80, and are expected to contain some identifying code.
Subsequent records within a format conform to the definitions below.

In the following the “format name” is the name by which the given format may be referred to; and the “format identifier” and “input/output list” are as defined in the FORTRAN 77 Standard.
The definition of “input/output list items” is extended here to include those embedded within an implied-DO list.
Wherever practical, list-directed input/output is specified (in which case the format identifier is simply an asterisk).

Some of the following data input formats are rather complex; these are best interpreted with the help of example data sets.

== Integer List

/ Format name: I
/ Format identifier: \*
/ Input/output list: List of input/output list items of type integer.

== Floating-point List

/ Format name: F
/ Format identifier: \*
/ Input/output list: List of input/output list items of type real or double precision.

== Logical List

/ Format name: L
/ Format identifier: \*
/ Input/output list: List of input/output list items of type logical.

== Character List

/ Format name: Cn (eg C80) where n is the length of the input/output list item(s) into/from which the data are transferred.
/ Format identifier: ‘(A)’
/ Input/output list: List of input/output list items of type character.

== Integer Grid-array

/ Format name: IG \
  This format has an associated FLAG whose value (\>1) is an upper bound on the range of values expected. If FLAG is less than 10 the integers are arranged as a grid of single digits.
/ Format identifier: ‘(I7,1X,nnnnI1)’ if FLAG\<10, where nnnn is the east-west extent of the grid; or \
  \* if FLAG\>=10
/ Input/output list: IY,(IG(IX,IY),IX=1,nnnn) repeated NY times, where NY is the north-south extent of the grid, IG is the integer array defined on the grid, and IY is the row number.
  Rows are numbered from south to north, but must appear in north-south order, ie row NY first, through to row 1 last.
  The data for each row must begin on a new record.

== Floating-point Grid-array

/ Format name: FG
/ Format identifier: \*
/ Input/output list: IY,(FG(IX,IY),IX=1,nnnn) Analogous to the input/output list for format IG above.
  FG is an array of type real or double precision.

== Floating-point Element-array

/ Format name: FA \
  This is a composite format made up of a logically determined sequence of simple formats. It provides a choice of methods for the specification of a field of values FA(1:NEL,1:N2) covering the entire set of SHETRAN elements, where FA is an array of type real or double precision, NEL is the total number of elements and N2 is the size of the second dimension of FA (a one-dimensional array has N2=1). Values may be given directly, N2 per element; or there may be user-defined categories, with N2 values per category; or there may be other special options. The identifying code (eg :XY41) specified for the composite format applies directly to the “initial component” (below); subsequent components have the code augmented by their identifying letter (eg :XY41a).

*Initial component:* Determines the specification method.

/ Format: I
/ Input/output list: NCAT, interpreted as follows: \
  \>0 number of user-defined categories; \
  \=0 no categories – use direct values; \
  \<0 special option (eg values derived from data defined elsewhere).

*Note:* The following two components (where present) are repeated as a pair N2 times, with subscript n increasing from 1 to N2.

*Component a:* Link element values (present only if NCAT=0 and the number of link elements is non-zero).

/ Format: F
/ Input/output list: (FA(iel,n),iel=1,NLF), where NLF is the number of channel-link elements.

*Component b:* Grid element values (present only if NCAT=0).

/ Format: FG
/ Input/output list: IY,(FA(IX,IY),IX=1,nnnn), See format FG above.

Grid-element values for the array FA (with second subscript fixed at n) are defined in terms of FG values via SHETRAN’s grid-to-element conversion array.

*Component c:* Values for each category (present only if NCAT\>0).

/ Format: F
/ Input/output list: ((FC(n,cat),n=1,N2),cat=1,NCAT) where FC is used temporarily to hold the values.

*Component d:* Category code for link elements (present only if NCAT\>1 and NLF \>0).

/ Format: I
/ Input/output list: (IA(iel),iel=1,NLF) such that IA and FC together define link-element values for FA thus: FA(iel,n) = FC (n,IA(iel)).

*Component e:* Category code for grid elements (present only if NCAT\>1)

/ Format: IG with FLAG=NCAT
/ Input/output list: IY,(IG(IX,IY),IX=1,nnnn), See format IG above.
  Analogous to component d above, except that associations are made via the grid-to-element index array.

*NB:* Bank element values are defined by association with their neighbouring grid elements, provided such a neighbour exists; otherwise an association is made with the opposite bank.

== Floating-point Column Element-array

/ Format name: FC \
  This is identical to FA above, except that no values are required for link elements: components a and d are therefore omitted.
