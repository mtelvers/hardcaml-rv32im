// The RISC-V board with DDR2 (src/board_ddr.ml): LiteDRAM's generated
// controller (ddr/build; its user port is named "zinc", from ZINC, where
// this came from) next to the Hardcaml design, which reaches it through
// Dram_bridge. This wrapper exists because the DDR2 data and strobe
// pins are bidirectional, which is simplest to pass through in Verilog.
module top (
    input  wire        CLK100MHZ,
    input  wire        CPU_RESETN,
    input  wire        UART_TXD_IN,
    output wire        UART_RXD_OUT,
    output wire [15:0] LED,
    output wire  [7:0] AN,
    output wire        CA, CB, CC, CD, CE, CF, CG, DP,
    output wire  [3:0] VGA_R,
    output wire  [3:0] VGA_G,
    output wire  [3:0] VGA_B,
    output wire        VGA_HS,
    output wire        VGA_VS,
    input  wire        PS2_CLK,
    input  wire        PS2_DATA,
    inout  wire        AUD_PWM,
    output wire        AUD_SD,
    output wire [12:0] ddr2_addr,
    output wire  [2:0] ddr2_ba,
    output wire        ddr2_ras_n,
    output wire        ddr2_cas_n,
    output wire        ddr2_we_n,
    output wire  [0:0] ddr2_ck_p,
    output wire  [0:0] ddr2_ck_n,
    output wire  [0:0] ddr2_cke,
    output wire  [0:0] ddr2_cs_n,
    output wire  [1:0] ddr2_dm,
    output wire  [0:0] ddr2_odt,
    inout  wire [15:0] ddr2_dq,
    inout  wire  [1:0] ddr2_dqs_p,
    inout  wire  [1:0] ddr2_dqs_n
);
  wire user_clk, user_rst, init_done;
  // The audio output is only ever pulled low or let float: the board pulls
  // it up (Digilent's reference manual: never drive it high).
  wire aud_pwm_level;
  assign AUD_PWM = aud_pwm_level ? 1'bz : 1'b0;
  wire wb_ack, wb_cyc, wb_stb, wb_we;
  wire [29:0] wb_adr;
  wire [31:0] wb_dat_r, wb_dat_w;
  wire [3:0] wb_sel;
  wire cmd_valid, cmd_ready, cmd_we, wdata_valid, wdata_ready, rdata_valid, rdata_ready;
  wire [23:0] cmd_addr;
  wire [7:0] wdata_we;
  wire [63:0] wdata_data, rdata_data;

  litedram_core dram (
      .clk(CLK100MHZ),
      .rst(~CPU_RESETN),
      .ddram_a(ddr2_addr),
      .ddram_ba(ddr2_ba),
      .ddram_ras_n(ddr2_ras_n),
      .ddram_cas_n(ddr2_cas_n),
      .ddram_we_n(ddr2_we_n),
      .ddram_clk_p(ddr2_ck_p),
      .ddram_clk_n(ddr2_ck_n),
      .ddram_cke(ddr2_cke),
      .ddram_cs_n(ddr2_cs_n),
      .ddram_dm(ddr2_dm),
      .ddram_odt(ddr2_odt),
      .ddram_dq(ddr2_dq),
      .ddram_dqs_p(ddr2_dqs_p),
      .ddram_dqs_n(ddr2_dqs_n),
      .ddram_reset_n(),  // DDR2 has no reset pin
      .init_done(init_done),
      .init_error(),
      .pll_locked(),
      .user_clk(user_clk),
      .user_rst(user_rst),
      .user_port_zinc_cmd_addr(cmd_addr),
      .user_port_zinc_cmd_ready(cmd_ready),
      .user_port_zinc_cmd_valid(cmd_valid),
      .user_port_zinc_cmd_we(cmd_we),
      .user_port_zinc_rdata_data(rdata_data),
      .user_port_zinc_rdata_ready(rdata_ready),
      .user_port_zinc_rdata_valid(rdata_valid),
      .user_port_zinc_wdata_data(wdata_data),
      .user_port_zinc_wdata_ready(wdata_ready),
      .user_port_zinc_wdata_valid(wdata_valid),
      .user_port_zinc_wdata_we(wdata_we),
      .wb_ctrl_ack(wb_ack),
      .wb_ctrl_adr(wb_adr),
      .wb_ctrl_bte(2'b00),
      .wb_ctrl_cti(3'b000),
      .wb_ctrl_cyc(wb_cyc),
      .wb_ctrl_dat_r(wb_dat_r),
      .wb_ctrl_dat_w(wb_dat_w),
      .wb_ctrl_err(),
      .wb_ctrl_sel(wb_sel),
      .wb_ctrl_stb(wb_stb),
      .wb_ctrl_we(wb_we)
  );

  board_ddr rv (
      .CLK100MHZ(CLK100MHZ),
      .CPU_RESETN(CPU_RESETN),
      .UART_TXD_IN(UART_TXD_IN),
      .UART_RXD_OUT(UART_RXD_OUT),
      .LED(LED),
      .AN(AN),
      .CA(CA), .CB(CB), .CC(CC), .CD(CD), .CE(CE), .CF(CF), .CG(CG), .DP(DP),
      .VGA_R(VGA_R), .VGA_G(VGA_G), .VGA_B(VGA_B), .VGA_HS(VGA_HS), .VGA_VS(VGA_VS),
      .PS2_CLK(PS2_CLK), .PS2_DATA(PS2_DATA),
      .aud_pwm_level(aud_pwm_level), .AUD_SD(AUD_SD),
      .dram_clock(user_clk),
      .dram_clear(user_rst),
      .init_done(init_done),
      .cmd_ready(cmd_ready),
      .wdata_ready(wdata_ready),
      .rdata_valid(rdata_valid),
      .rdata_data(rdata_data),
      .wb_ack(wb_ack),
      .wb_dat_r(wb_dat_r),
      .cmd_valid(cmd_valid),
      .cmd_we(cmd_we),
      .cmd_addr(cmd_addr),
      .wdata_valid(wdata_valid),
      .wdata_we(wdata_we),
      .wdata_data(wdata_data),
      .rdata_ready(rdata_ready),
      .wb_adr(wb_adr),
      .wb_dat_w(wb_dat_w),
      .wb_cyc(wb_cyc),
      .wb_stb(wb_stb),
      .wb_we(wb_we),
      .wb_sel(wb_sel)
  );
endmodule
