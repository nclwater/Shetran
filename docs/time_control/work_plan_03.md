Please setup a work plan into the directory docs/time_control/work_plan03. It should contain the following:

- 01_error_control: implement it. Decisions: 1. recommended; 2. recommended, make the trade-off explicit in the manual; 3. recommended, warning into PRI if an old file is loaded.
- 02_long_example: don't add, but add a section in the user manual about runtime optimisation and model accuracy and how it can be controlled.
- 03_low_start: decision: recommended
- 04_soil_temperature: option to run it with a set temperature for soils, whose default is 10°C (as is now).
- 05_water_balance: implement. Add, as proposed, sediment and contaminants overviews as well.
- 06_gate_step: implement.
- 07_pgo_build: drop the build
- 08_link_contaminants: as recommended, do it first
- 09_bed_layers: decision: recommended.
- 10_mixed_form: implement with the old/current form as an option (default: new one). Document. Results of models may change. And elastic storage under pressure sounds good.
- 11_other_defects: List: 1. check for and stop with error; 2. fix (with switch to keep the old behaviour, switch is off i.e. evaporation from the channels are computed - would also fix 8); 4. fix; 9. fix. Any others, write info to docs/code_analysis/_ongoing_defects/, one file per issue, written newly at the end of the work package.
- 12_fine_sediment: Implement the limit. NEPS should be recommended in the manual and the behaviour which might be present on the first day, documented. In general, the start of any model is known to often have strangeness going on until everything has "settled in". Take that into account in your assessments (and add something about it to AGENTS.md and search whether there's already some skills out there for it). 

Decisions from the /home/tolstoi/Code/shetran_work/shetran/docs/time_control/questions_03/README.md: 1.already answered; 2.yes; 3.yes; 4.yes; 5.optional record, give example is the manual; 6.yes; 7.now; 8.yes; 9.yes

Extra findings: 2. can cmake be guarded against this specific compiler version on Linux? If so, please do so and also document in the development documentation under something like "compiler problems" where both this compiler behaviour and the difference in compiler output are documented 4. Implement the "film". Make it an option, default is on.
