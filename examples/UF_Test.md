# Ultrafiltration Example Plant

## Structure:

The plant is made of a main tank, containing the fluid to be processed, a product tank that contains the processed fluid, a three-way membrane filter that is the core of the process and the valves, pump, sensors necesasry to cycle the fluid.

## Components:

* TK1: Main Tank - Contains the fluid to filter
* TK2: Permeate Tank - Contains the product, that is the fluid that passed through the filter
* UF1: UltraFiltration Cartridge - The filter that implements the process.
* P1: Main Pump - pushes the fluid from TK1 to UF1
* FCV1: Return Valve - controls the flow of Retentate (the fluid retained by the filter and returned to TK1)
* FCV2: Output Valve - controls the flow of Permeate (the fluid that passed trough the filter)
* FV1: Circuit Valve - Opens as soon as P1 starts, closes if P1 stops or UF1 has an alarm. Not important  for this demo, assume always open.
* FT1: Total Flow - Measures the flow of processed fluid
* FT2: Permeate Flow - Measures the flow of Permeate
* PT1: Retentate Pressure - Measures the pressure of Retentate
* PT2: Permeate Pressure - Measures the pressure of Permeate

## Process:

1. **Start** - Initially P1 starts, FCV1 is completely open (100%) and FCV2 completely closed (0%). All the fluid pushed by P trough UF flows passes through the return line via FCV1 and to TK1. Nothing is filtered. PT1 and PT2 read the same value. During this step the controller is not active.
2. **Process** - FCV2 opens, part of the fluid passes through the outlet line via FCV2 and reaches TK2. The controller drives the spped of P1 and the setpoints of FCV1 and FCV2 to ensure that

   1. FT2 follows a setpoint
   2. PT1-PT2 remains below a breaking threshold

* The higher FT1, the higher is FT2, with all the rest unchanged
* The higher PT1-PT2, the higher is FT2, with all the rest unchanged
* Closing FCV1 increases PT1 and reduces FT1, with all the rest unchanged
* Closing FCV2 increases PT2 and reduces FT2, with all the rest unchanged

The amount of fluid that passes through the filter falls with time, because the filter cloghs. For this demo, no backflow is to be considered, but this phenomenon should be simulated.
