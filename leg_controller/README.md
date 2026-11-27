# Second generation

An idea of second generation of hexapod controller is to use separate MCU to control motors of each leg, as well as central MCU to coordinate all legs.
Standard electronics of DS3218 PRO servo motors is expected to be replaced by custom componets.
This should allow to use hierarhical position/velocity/torque control loops, and at least make movement smother and smarter.

## Leg Controller

 * STM32G431: MCU
 * DRV8874: H-bridge for motors
 * MT6701: absolute position sensor
