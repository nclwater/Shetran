# Question 5: Unit of `snow_dep`

> *"The depth of the snowpack, snow_dep, is written in millimetres of snow. The attribute units in the file says m, which is wrong.": would need fixing
> in code.*

**Fixed.** The attribute is now `mm` (`visualisation_interface_centre.f90`). The values did not change. They are millimetres of **snow**, not of water.

* Scripts that read the attribute and convert to metres now get a different result. Scripts that ignore it are not affected.
* The unit also appears in `*_check_vis_plan.txt`. So this file differs from the baseline in **all** examples (one line), until `output_should/` is
  updated. I did not do that.
* Updated: `format_hdf5.md`, user manual, developer guide, changelog.
