Jane Street Advent of FPGA 2025- Pradyun Chandramouli
===========================
Hardcaml Implementations of Advent of Code Puzzles

## Overview

This repository contains my submissions for the Jane Street Advent of FPGA 2025 challenge. I implemented selected Advent of Code 2025 puzzles as fully synthesizable hardware using Hardcaml, an OCaml based hardware description language.

Rather than treating these puzzles as software problems, the goal was to rethink each task as a hardware architecture problem. This meant designing explicit state machines, managing on chip memory, and working with realistic streaming style interfaces instead of unbounded software data structures.

All designs are written in Hardcaml and generate synthesizable RTL. 


## Included Designs

Day 1 Divisibility Counter

File
divisibility_counter.ml

This module implements the Day 1 puzzle logic as a streaming hardware block.

High level behavior
The design starts from an initial accumulator value of 50. Each valid input value is added to the accumulator. The accumulator is then normalized to stay within the range 0 to 99 by either adding or subtracting 100. Every time normalization occurs it is counted as a crossing. Whenever the normalized value equals zero it is counted as a zero event.

Hardware approach
A small finite state machine controls input acceptance, normalization, and result emission. All arithmetic is performed with fixed width registers. Overflow and wrap around are explicitly detected and handled. Results are emitted with valid signals to match realistic hardware interfaces.

Outputs
Total number of zeros found
Total number of normalization crossings
Ready signal for flow control

Day 3 Digit Analyzer

File
digit_analyzer.ml

This module implements the Day 3 puzzle logic using a more involved control and memory structure.

High level behavior
The input number is decomposed into base 10 digits using a hardware friendly division by 10 technique. Digits are stored in an internal RAM. A sliding window greedy selection process then reconstructs a target length number by repeatedly selecting the maximum digit within the active window. The reconstructed number is accumulated into a running grand total.

Hardware approach
The design uses an explicit multi state finite state machine to sequence decomposition, scanning, digit selection, reconstruction, and accumulation. A small synchronous RAM is used to store digits. Division by 10 is implemented using a multiplication based approximation suitable for hardware. All control flow is explicit and cycle accurate.

Key architectural elements
Digit storage using on chip RAM
Greedy selection implemented as a sequential scan
Fixed width arithmetic throughout
Clear separation of control and datapath logic

Outputs
Final grand total with valid signaling
Ready signal to indicate acceptance of new inputs

### Interfaces and Synthesis

All modules use realistic hardware interfaces with
Clock and synchronous clear
Explicit start and finish signals
Valid ready style handshaking on outputs

The designs are intended to be synthesizable without modification. While I did not target a specific FPGA board, all constructs used are compatible with standard synthesis flows.


### Notes
Pradyun Chandramouli

University of Illinois Urbana-Champaign

