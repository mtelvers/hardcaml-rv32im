## Nexys A7-100T pins used by the board design (RISC-V core, UART loader, VGA).
## Lines copied (uncommented) from Digilent's Nexys-A7-100T-Master.xdc in this directory.

set_property -dict { PACKAGE_PIN E3    IOSTANDARD LVCMOS33 } [get_ports { CLK100MHZ }]; #IO_L12P_T1_MRCC_35 Sch=clk100mhz
create_clock -add -name sys_clk_pin -period 10.00 -waveform {0 5} [get_ports {CLK100MHZ}];
set_property -dict { PACKAGE_PIN H17   IOSTANDARD LVCMOS33 } [get_ports { LED[0] }]; #IO_L18P_T2_A24_15 Sch=led[0]
set_property -dict { PACKAGE_PIN K15   IOSTANDARD LVCMOS33 } [get_ports { LED[1] }]; #IO_L24P_T3_RS1_15 Sch=led[1]
set_property -dict { PACKAGE_PIN J13   IOSTANDARD LVCMOS33 } [get_ports { LED[2] }]; #IO_L17N_T2_A25_15 Sch=led[2]
set_property -dict { PACKAGE_PIN N14   IOSTANDARD LVCMOS33 } [get_ports { LED[3] }]; #IO_L8P_T1_D11_14 Sch=led[3]
set_property -dict { PACKAGE_PIN R18   IOSTANDARD LVCMOS33 } [get_ports { LED[4] }]; #IO_L7P_T1_D09_14 Sch=led[4]
set_property -dict { PACKAGE_PIN V17   IOSTANDARD LVCMOS33 } [get_ports { LED[5] }]; #IO_L18N_T2_A11_D27_14 Sch=led[5]
set_property -dict { PACKAGE_PIN U17   IOSTANDARD LVCMOS33 } [get_ports { LED[6] }]; #IO_L17P_T2_A14_D30_14 Sch=led[6]
set_property -dict { PACKAGE_PIN U16   IOSTANDARD LVCMOS33 } [get_ports { LED[7] }]; #IO_L18P_T2_A12_D28_14 Sch=led[7]
set_property -dict { PACKAGE_PIN V16   IOSTANDARD LVCMOS33 } [get_ports { LED[8] }]; #IO_L16N_T2_A15_D31_14 Sch=led[8]
set_property -dict { PACKAGE_PIN T15   IOSTANDARD LVCMOS33 } [get_ports { LED[9] }]; #IO_L14N_T2_SRCC_14 Sch=led[9]
set_property -dict { PACKAGE_PIN U14   IOSTANDARD LVCMOS33 } [get_ports { LED[10] }]; #IO_L22P_T3_A05_D21_14 Sch=led[10]
set_property -dict { PACKAGE_PIN T16   IOSTANDARD LVCMOS33 } [get_ports { LED[11] }]; #IO_L15N_T2_DQS_DOUT_CSO_B_14 Sch=led[11]
set_property -dict { PACKAGE_PIN V15   IOSTANDARD LVCMOS33 } [get_ports { LED[12] }]; #IO_L16P_T2_CSI_B_14 Sch=led[12]
set_property -dict { PACKAGE_PIN V14   IOSTANDARD LVCMOS33 } [get_ports { LED[13] }]; #IO_L22N_T3_A04_D20_14 Sch=led[13]
set_property -dict { PACKAGE_PIN V12   IOSTANDARD LVCMOS33 } [get_ports { LED[14] }]; #IO_L20N_T3_A07_D23_14 Sch=led[14]
set_property -dict { PACKAGE_PIN V11   IOSTANDARD LVCMOS33 } [get_ports { LED[15] }]; #IO_L21N_T3_DQS_A06_D22_14 Sch=led[15]
set_property -dict { PACKAGE_PIN T10   IOSTANDARD LVCMOS33 } [get_ports { CA }]; #IO_L24N_T3_A00_D16_14 Sch=ca
set_property -dict { PACKAGE_PIN R10   IOSTANDARD LVCMOS33 } [get_ports { CB }]; #IO_25_14 Sch=cb
set_property -dict { PACKAGE_PIN K16   IOSTANDARD LVCMOS33 } [get_ports { CC }]; #IO_25_15 Sch=cc
set_property -dict { PACKAGE_PIN K13   IOSTANDARD LVCMOS33 } [get_ports { CD }]; #IO_L17P_T2_A26_15 Sch=cd
set_property -dict { PACKAGE_PIN P15   IOSTANDARD LVCMOS33 } [get_ports { CE }]; #IO_L13P_T2_MRCC_14 Sch=ce
set_property -dict { PACKAGE_PIN T11   IOSTANDARD LVCMOS33 } [get_ports { CF }]; #IO_L19P_T3_A10_D26_14 Sch=cf
set_property -dict { PACKAGE_PIN L18   IOSTANDARD LVCMOS33 } [get_ports { CG }]; #IO_L4P_T0_D04_14 Sch=cg
set_property -dict { PACKAGE_PIN H15   IOSTANDARD LVCMOS33 } [get_ports { DP }]; #IO_L19N_T3_A21_VREF_15 Sch=dp
set_property -dict { PACKAGE_PIN J17   IOSTANDARD LVCMOS33 } [get_ports { AN[0] }]; #IO_L23P_T3_FOE_B_15 Sch=an[0]
set_property -dict { PACKAGE_PIN J18   IOSTANDARD LVCMOS33 } [get_ports { AN[1] }]; #IO_L23N_T3_FWE_B_15 Sch=an[1]
set_property -dict { PACKAGE_PIN T9    IOSTANDARD LVCMOS33 } [get_ports { AN[2] }]; #IO_L24P_T3_A01_D17_14 Sch=an[2]
set_property -dict { PACKAGE_PIN J14   IOSTANDARD LVCMOS33 } [get_ports { AN[3] }]; #IO_L19P_T3_A22_15 Sch=an[3]
set_property -dict { PACKAGE_PIN P14   IOSTANDARD LVCMOS33 } [get_ports { AN[4] }]; #IO_L8N_T1_D12_14 Sch=an[4]
set_property -dict { PACKAGE_PIN T14   IOSTANDARD LVCMOS33 } [get_ports { AN[5] }]; #IO_L14P_T2_SRCC_14 Sch=an[5]
set_property -dict { PACKAGE_PIN K2    IOSTANDARD LVCMOS33 } [get_ports { AN[6] }]; #IO_L23P_T3_35 Sch=an[6]
set_property -dict { PACKAGE_PIN U13   IOSTANDARD LVCMOS33 } [get_ports { AN[7] }]; #IO_L23N_T3_A02_D18_14 Sch=an[7]
set_property -dict { PACKAGE_PIN C12   IOSTANDARD LVCMOS33 } [get_ports { CPU_RESETN }]; #IO_L3P_T0_DQS_AD1P_15 Sch=cpu_resetn
set_property -dict { PACKAGE_PIN C4    IOSTANDARD LVCMOS33 } [get_ports { UART_TXD_IN }]; #IO_L7P_T1_AD6P_35 Sch=uart_txd_in
set_property -dict { PACKAGE_PIN D4    IOSTANDARD LVCMOS33 } [get_ports { UART_RXD_OUT }]; #IO_L11N_T1_SRCC_35 Sch=uart_rxd_out

## Configuration bank voltage. Not in Digilent's file; without it Vivado warns
## (DRC CFGBVS-1). The Nexys A7 configuration bank runs at 3.3 V.
set_property CFGBVS VCCO [current_design]
set_property CONFIG_VOLTAGE 3.3 [current_design]
#VGA Connector
set_property -dict { PACKAGE_PIN A3    IOSTANDARD LVCMOS33 } [get_ports { VGA_R[0] }]; #IO_L8N_T1_AD14N_35 Sch=vga_r[0]
set_property -dict { PACKAGE_PIN B4    IOSTANDARD LVCMOS33 } [get_ports { VGA_R[1] }]; #IO_L7N_T1_AD6N_35 Sch=vga_r[1]
set_property -dict { PACKAGE_PIN C5    IOSTANDARD LVCMOS33 } [get_ports { VGA_R[2] }]; #IO_L1N_T0_AD4N_35 Sch=vga_r[2]
set_property -dict { PACKAGE_PIN A4    IOSTANDARD LVCMOS33 } [get_ports { VGA_R[3] }]; #IO_L8P_T1_AD14P_35 Sch=vga_r[3]
set_property -dict { PACKAGE_PIN C6    IOSTANDARD LVCMOS33 } [get_ports { VGA_G[0] }]; #IO_L1P_T0_AD4P_35 Sch=vga_g[0]
set_property -dict { PACKAGE_PIN A5    IOSTANDARD LVCMOS33 } [get_ports { VGA_G[1] }]; #IO_L3N_T0_DQS_AD5N_35 Sch=vga_g[1]
set_property -dict { PACKAGE_PIN B6    IOSTANDARD LVCMOS33 } [get_ports { VGA_G[2] }]; #IO_L2N_T0_AD12N_35 Sch=vga_g[2]
set_property -dict { PACKAGE_PIN A6    IOSTANDARD LVCMOS33 } [get_ports { VGA_G[3] }]; #IO_L3P_T0_DQS_AD5P_35 Sch=vga_g[3]
set_property -dict { PACKAGE_PIN B7    IOSTANDARD LVCMOS33 } [get_ports { VGA_B[0] }]; #IO_L2P_T0_AD12P_35 Sch=vga_b[0]
set_property -dict { PACKAGE_PIN C7    IOSTANDARD LVCMOS33 } [get_ports { VGA_B[1] }]; #IO_L4N_T0_35 Sch=vga_b[1]
set_property -dict { PACKAGE_PIN D7    IOSTANDARD LVCMOS33 } [get_ports { VGA_B[2] }]; #IO_L6N_T0_VREF_35 Sch=vga_b[2]
set_property -dict { PACKAGE_PIN D8    IOSTANDARD LVCMOS33 } [get_ports { VGA_B[3] }]; #IO_L4P_T0_35 Sch=vga_b[3]
set_property -dict { PACKAGE_PIN B11   IOSTANDARD LVCMOS33 } [get_ports { VGA_HS }]; #IO_L4P_T0_15 Sch=vga_hs
set_property -dict { PACKAGE_PIN B12   IOSTANDARD LVCMOS33 } [get_ports { VGA_VS }]; #IO_L3N_T0_DQS_AD1N_15 Sch=vga_vs
set_property -dict { PACKAGE_PIN F4    IOSTANDARD LVCMOS33 PULLUP true } [get_ports { PS2_CLK }]; #IO_L13P_T2_MRCC_35 Sch=ps2_clk
set_property -dict { PACKAGE_PIN B2    IOSTANDARD LVCMOS33 PULLUP true } [get_ports { PS2_DATA }]; #IO_L10N_T1_AD15N_35 Sch=ps2_data

## DDR2 (from ZINC's zinc_ddr.xdc: the pins, LiteDRAM's timing exceptions).
set_property CFGBVS VCCO [current_design]
set_property CONFIG_VOLTAGE 3.3 [current_design]
set_property -dict { PACKAGE_PIN M4 IOSTANDARD SSTL18_II SLEW FAST } [get_ports { ddr2_addr[0] }]
set_property -dict { PACKAGE_PIN P4 IOSTANDARD SSTL18_II SLEW FAST } [get_ports { ddr2_addr[1] }]
set_property -dict { PACKAGE_PIN M6 IOSTANDARD SSTL18_II SLEW FAST } [get_ports { ddr2_addr[2] }]
set_property -dict { PACKAGE_PIN T1 IOSTANDARD SSTL18_II SLEW FAST } [get_ports { ddr2_addr[3] }]
set_property -dict { PACKAGE_PIN L3 IOSTANDARD SSTL18_II SLEW FAST } [get_ports { ddr2_addr[4] }]
set_property -dict { PACKAGE_PIN P5 IOSTANDARD SSTL18_II SLEW FAST } [get_ports { ddr2_addr[5] }]
set_property -dict { PACKAGE_PIN M2 IOSTANDARD SSTL18_II SLEW FAST } [get_ports { ddr2_addr[6] }]
set_property -dict { PACKAGE_PIN N1 IOSTANDARD SSTL18_II SLEW FAST } [get_ports { ddr2_addr[7] }]
set_property -dict { PACKAGE_PIN L4 IOSTANDARD SSTL18_II SLEW FAST } [get_ports { ddr2_addr[8] }]
set_property -dict { PACKAGE_PIN N5 IOSTANDARD SSTL18_II SLEW FAST } [get_ports { ddr2_addr[9] }]
set_property -dict { PACKAGE_PIN R2 IOSTANDARD SSTL18_II SLEW FAST } [get_ports { ddr2_addr[10] }]
set_property -dict { PACKAGE_PIN K5 IOSTANDARD SSTL18_II SLEW FAST } [get_ports { ddr2_addr[11] }]
set_property -dict { PACKAGE_PIN N6 IOSTANDARD SSTL18_II SLEW FAST } [get_ports { ddr2_addr[12] }]
set_property -dict { PACKAGE_PIN P2 IOSTANDARD SSTL18_II SLEW FAST } [get_ports { ddr2_ba[0] }]
set_property -dict { PACKAGE_PIN P3 IOSTANDARD SSTL18_II SLEW FAST } [get_ports { ddr2_ba[1] }]
set_property -dict { PACKAGE_PIN R1 IOSTANDARD SSTL18_II SLEW FAST } [get_ports { ddr2_ba[2] }]
set_property -dict { PACKAGE_PIN N4 IOSTANDARD SSTL18_II SLEW FAST } [get_ports { ddr2_ras_n }]
set_property -dict { PACKAGE_PIN L1 IOSTANDARD SSTL18_II SLEW FAST } [get_ports { ddr2_cas_n }]
set_property -dict { PACKAGE_PIN N2 IOSTANDARD SSTL18_II SLEW FAST } [get_ports { ddr2_we_n }]
set_property -dict { PACKAGE_PIN T6 IOSTANDARD SSTL18_II SLEW FAST } [get_ports { ddr2_dm[0] }]
set_property -dict { PACKAGE_PIN U1 IOSTANDARD SSTL18_II SLEW FAST } [get_ports { ddr2_dm[1] }]
set_property -dict { PACKAGE_PIN R7 IOSTANDARD SSTL18_II SLEW FAST IN_TERM UNTUNED_SPLIT_50 } [get_ports { ddr2_dq[0] }]
set_property -dict { PACKAGE_PIN V6 IOSTANDARD SSTL18_II SLEW FAST IN_TERM UNTUNED_SPLIT_50 } [get_ports { ddr2_dq[1] }]
set_property -dict { PACKAGE_PIN R8 IOSTANDARD SSTL18_II SLEW FAST IN_TERM UNTUNED_SPLIT_50 } [get_ports { ddr2_dq[2] }]
set_property -dict { PACKAGE_PIN U7 IOSTANDARD SSTL18_II SLEW FAST IN_TERM UNTUNED_SPLIT_50 } [get_ports { ddr2_dq[3] }]
set_property -dict { PACKAGE_PIN V7 IOSTANDARD SSTL18_II SLEW FAST IN_TERM UNTUNED_SPLIT_50 } [get_ports { ddr2_dq[4] }]
set_property -dict { PACKAGE_PIN R6 IOSTANDARD SSTL18_II SLEW FAST IN_TERM UNTUNED_SPLIT_50 } [get_ports { ddr2_dq[5] }]
set_property -dict { PACKAGE_PIN U6 IOSTANDARD SSTL18_II SLEW FAST IN_TERM UNTUNED_SPLIT_50 } [get_ports { ddr2_dq[6] }]
set_property -dict { PACKAGE_PIN R5 IOSTANDARD SSTL18_II SLEW FAST IN_TERM UNTUNED_SPLIT_50 } [get_ports { ddr2_dq[7] }]
set_property -dict { PACKAGE_PIN T5 IOSTANDARD SSTL18_II SLEW FAST IN_TERM UNTUNED_SPLIT_50 } [get_ports { ddr2_dq[8] }]
set_property -dict { PACKAGE_PIN U3 IOSTANDARD SSTL18_II SLEW FAST IN_TERM UNTUNED_SPLIT_50 } [get_ports { ddr2_dq[9] }]
set_property -dict { PACKAGE_PIN V5 IOSTANDARD SSTL18_II SLEW FAST IN_TERM UNTUNED_SPLIT_50 } [get_ports { ddr2_dq[10] }]
set_property -dict { PACKAGE_PIN U4 IOSTANDARD SSTL18_II SLEW FAST IN_TERM UNTUNED_SPLIT_50 } [get_ports { ddr2_dq[11] }]
set_property -dict { PACKAGE_PIN V4 IOSTANDARD SSTL18_II SLEW FAST IN_TERM UNTUNED_SPLIT_50 } [get_ports { ddr2_dq[12] }]
set_property -dict { PACKAGE_PIN T4 IOSTANDARD SSTL18_II SLEW FAST IN_TERM UNTUNED_SPLIT_50 } [get_ports { ddr2_dq[13] }]
set_property -dict { PACKAGE_PIN V1 IOSTANDARD SSTL18_II SLEW FAST IN_TERM UNTUNED_SPLIT_50 } [get_ports { ddr2_dq[14] }]
set_property -dict { PACKAGE_PIN T3 IOSTANDARD SSTL18_II SLEW FAST IN_TERM UNTUNED_SPLIT_50 } [get_ports { ddr2_dq[15] }]
set_property -dict { PACKAGE_PIN U9 IOSTANDARD DIFF_SSTL18_II SLEW FAST } [get_ports { ddr2_dqs_p[0] }]
set_property -dict { PACKAGE_PIN U2 IOSTANDARD DIFF_SSTL18_II SLEW FAST } [get_ports { ddr2_dqs_p[1] }]
set_property -dict { PACKAGE_PIN V9 IOSTANDARD DIFF_SSTL18_II SLEW FAST } [get_ports { ddr2_dqs_n[0] }]
set_property -dict { PACKAGE_PIN V2 IOSTANDARD DIFF_SSTL18_II SLEW FAST } [get_ports { ddr2_dqs_n[1] }]
set_property -dict { PACKAGE_PIN L6 IOSTANDARD DIFF_SSTL18_II SLEW FAST } [get_ports { ddr2_ck_p[0] }]
set_property -dict { PACKAGE_PIN L5 IOSTANDARD DIFF_SSTL18_II SLEW FAST } [get_ports { ddr2_ck_n[0] }]
set_property -dict { PACKAGE_PIN M1 IOSTANDARD SSTL18_II SLEW FAST } [get_ports { ddr2_cke[0] }]
set_property -dict { PACKAGE_PIN M3 IOSTANDARD SSTL18_II SLEW FAST } [get_ports { ddr2_odt[0] }]
set_property -dict { PACKAGE_PIN K6 IOSTANDARD SSTL18_II SLEW FAST } [get_ports { ddr2_cs_n[0] }]
set_property INTERNAL_VREF 0.900 [get_iobanks 34]
set_false_path -quiet -through [get_nets -hierarchical -filter {mr_ff == TRUE}]
set_false_path -quiet -to [get_pins -filter {REF_PIN_NAME == PRE} -of_objects [get_cells -hierarchical -filter {ars_ff1 == TRUE || ars_ff2 == TRUE}]]
set_max_delay 2 -quiet -from [get_pins -filter {REF_PIN_NAME == C} -of_objects [get_cells -hierarchical -filter {ars_ff1 == TRUE}]] -to [get_pins -filter {REF_PIN_NAME == D} -of_objects [get_cells -hierarchical -filter {ars_ff2 == TRUE}]]
set_property -dict { PACKAGE_PIN A11   IOSTANDARD LVCMOS33 } [get_ports { AUD_PWM }]; #IO_L4N_T0_15 Sch=aud_pwm
set_property -dict { PACKAGE_PIN D12   IOSTANDARD LVCMOS33 } [get_ports { AUD_SD }]; #IO_L6P_T0_15 Sch=aud_sd
## board_ddr_50: the core (our MMCM, 50 MHz) and LiteDRAM's user clock (its
## PLL, 75 MHz) only meet in Dram_bridge, which hands over with toggles
## through two-flop synchronisers and holds its request and answer registers
## steady while the other side reads them: the crossings aren't timed paths.
set_clock_groups -asynchronous \
  -group [get_clocks -of_objects [get_pins rv/mmcm/CLKOUT0]] \
  -group [get_clocks -of_objects [get_pins dram/PLLE2_ADV/CLKOUT1]]
