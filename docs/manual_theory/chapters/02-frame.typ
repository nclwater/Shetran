#import "../../manual_common/boxes.typ": source-note
#import "../figures/frame.typ": computational-elements, data-exchange, execution-order, timestep-example

= Frame Module <ch-frame>

#source-note(<shetran-water-flow>)[Section 2 of the report.]

== Introduction

The Frame module of SHETRAN provides the overall control of a simulation including its initialisation, simulation timesteps, results output, and termination.
The following functions are performed by the module:

#[
#set enum(numbering: "(i)")
+ general data are read from the Frame input file;
+ element numbers, sizes and areas are assigned to each discretization element (grid, bank or channel link), linkages between elements are set up, and the total catchment area is calculated and checked;
+ reading and initialisation of input data for all other modules is controlled;
+ the computational timestep is calculated, based on the current meteorological data and the timestep reduction criteria;
+ each of the flow modules, and sediment and contaminant components, is called for each timestep, where required;
+ internal boundary data exchanges between the modules are calculated;
+ summary results are printed to the ASCII output file;
+ detailed simulation output is written to the HDF files, for display;
+ the simulation is terminated and final statistics reported.
]

== Computation elements <sec-elements>

There are three types of spatial discretization elements set up for a SHETRAN simulation (see @fig-elements):

#[
#set enum(numbering: "(i)")
+ Grid elements. These are the basic computational element making up most of the catchment area; they are rectangular in shape, based on a mesh-centred discretisation in both $x$ and $y$ directions (i.e. the boundary between two grid elements is at the mid-point between the two computational nodes);
+ Channel links. The catchment channel network is described by channel links running along the edges of grid elements; each link has the same length as the grid that it runs adjacent to, and can be assigned an individual width and cross-section; the computational node is at the centre of the channel link; it is assumed that channel widths are small relative to the adjacent grid elements;
+ Bank elements. Bank elements are narrow strips of land along each side of channel links, with length equal to the length of the link, and a fixed width; the computational node is at the centre of the bank element; it is assumed that bank elements are narrow relative to the adjacent grid elements.
]

#figure(computational-elements,
  caption: [Computational elements in SHETRAN. $Delta x$ and $Delta y$ are the dimensions of the basic computational grid],
) <fig-elements>

== Component and module execution <sec-execution>

For every simulation, the three basic flow modules are automatically included: variably saturated zone (VSS), evapotranspiration/interception (ET) and overland/channel (OC).
For each timestep, the VSS and OC modules are called in sequence (see @fig-execution).
Owing to the close interaction between the VSS, ET, and optionally the SM modules, these three are coupled at each timestep.
The SY and CM components are called, if required, at the end of a timestep, when all flow variables at time level $n + 1$ are available.

#figure(execution-order,
  caption: [Order of execution of components and modules. The BK module is integrated into each of the flow modules],
) <fig-execution>

== Timestep calculations <sec-timestep>

Each of the components of SHETRAN uses the same timestep, but the timestep can vary throughout a simulation.
During dry periods the timestep can be relatively large (a basic timestep of one or two hours is often used).
During a storm event rates of infiltration into the ground and surface runoff can both vary rapidly, so a smaller timestep must be used.
The timestep is modified in SHETRAN based on user-defined criteria for rates of rainfall.
A maximum amount of rainfall allowed in any one timestep is specified.
If the rainfall rate within the current timestep exceeds this figure, the timestep is reduced (see example in @fig-timestep).
At the end of the rainfall event, the timestep is increased by a fixed ratio until the basic timestep is again reached.

The program shortens the timestep in three further cases:

- At the start of a simulation it begins with 5% of the basic timestep, which then grows by 3% in each of about 100 steps. This is not done after a hotstart.
- It is at most 0.5 hours when there is a snowpack and the air temperature is above 0~°C.
- It is divided by 10 or 100 after convergence errors.

#figure(timestep-example,
  caption: [Example of timestep calculations. Basic timestep = TMAX; maximum rainfall allowed per timestep = 0.5 mm],
) <fig-timestep>

== Data passed between flow modules

During a SHETRAN simulation, each of the flow modules uses head and flow boundary data from the other modules.
These internal boundary conditions are passed between the modules within a timestep during the normal sequence of execution, and from one timestep to the next (see @fig-data-exchange).
Interactions between modules take place, as far as possible, using data at time level $n + 1$ (i.e. at the end of a timestep).
The flow component passes data to the sediment and contaminant components, but does not receive data in return.

#figure(data-exchange, kind: image,
  caption: [Data exchange between flow modules],
) <fig-data-exchange>

== Results output

The normal method for extracting and presenting results is by writing to HDF files.
These are read and displayed by free HDF Viewer software.
The available methods of display include time-series of values at any point within the three-dimensional catchment grid, spatial distributions at any time as areal grid plots, slices through the subsurface at any depth, and vertical profiles of subsurface variables.
A wide range of flow, sediment, and contaminant variables are available.

Initialisation data, diagnostic information, discharge at the outlet and summary statistics are written to formatted ASCII files.
