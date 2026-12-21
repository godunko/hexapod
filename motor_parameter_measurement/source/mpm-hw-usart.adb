--
--  Copyright (C) 2026, Vadim Godunko
--
--  SPDX-License-Identifier: Apache-2.0
--

pragma Ada_2022;

with A0B.Peripherals.USART;
with A0B.STM32G4.Peripherals;

with MPM.HW.Constants;
with MPM.HW.Pin_Control;
with MPM.HW.RCC;

package body MPM.HW.USART is

   RTO : constant := 115_200 * 50 / 1000;  --  50 ms

   USART3 : A0B.Peripherals.USART.USART_Registers
     with Import, Address => A0B.STM32G4.Peripherals.USART3_Base;

   procedure Configure_USART3;

   ----------------------
   -- Configure_USART3 --
   ----------------------

   procedure Configure_USART3 is
   begin
      USART3.USART_CR1 :=
        (@ with delta
           RXFFIE  => False,  --  0: Interrupt inhibited
           TXFEIE  => False,  --  0: Interrupt inhibited
           FIFOEN  => True,   --  1: FIFO mode is enabled.
           M1      => 0,
           --  M[1:0] = ‘00’: 1 start bit, 8 Data bits, n Stop bit
           EOBIE   => False,  --  0: Interrupt inhibited
           RTOIE   => False,  --  0: Interrupt inhibited
           DEAT    => 0,      --  XXX Irrelevant ???
           DEDT    => 0,      --  XXX Irrelevant ???
           OVER8   => False,  --  0: Oversampling by 16
           CMIE    => False,  --  0: Interrupt inhibited
           MME     => False,  --  0: Receiver in active mode permanently
           M0      => 0,
           --  M[1:0] = ‘00’: 1 start bit, 8 Data bits, n Stop bit
           WAKE    => False,  --  0: Idle line
           PCE     => False,  --  0: Parity control disabled
      --  PS      : Boolean;  --  Irrelevant
           PEIE    => False,  --  0: Interrupt inhibited
           TXFNFIE => False,  --  0: Interrupt inhibited
           TCIE    => False,  --  0: Interrupt inhibited
           RXFNEIE => False,  --  0: Interrupt inhibited
           IDLEIE  => False,  --  0: Interrupt inhibited
           TE      => False,  --  0: Transmitter is disabled
           RE      => False,  --  0: Receiver is disabled
           UESM    => False,
           --  0: USART not able to wake up the MCU from low-power mode.
           UE      => False);
           --  0: USART prescaler and outputs disabled, low-power mode

      USART3.USART_CR2 :=
        (@ with delta
           RTOEN    => True,    --  1: Receiver timeout feature enabled.
           ABREN    => False,   --  0: Auto baud rate detection is disabled.
           MSBFIRST => False,
           --  0: data is transmitted/received with data bit 0 first,
           --  following the start bit.
           DATAINV  => False,
           --  0: Logical data from the data register are send/received in
           --  positive/direct logic. (1 = H, 0 = L)
           TXINV    => False,
           --  0: TX pin signal works using the standard logic levels
           --  (VDD =1/idle, Gnd = 0/mark)
           RXINV    => False,
           --  0: RX pin signal works using the standard logic levels
           --  (VDD =1/idle, Gnd = 0/mark)
           SWAP     => False,
           --  0: TX/RX pins are used as defined in standard pinout
           LINEN    => False,   --  0: LIN mode disabled
           STOP     => 2#00#,   --  00: 1 stop bit
           CLKEN    => False,   --  0: CK pin disabled
           LBDIE    => False,   --  0: Interrupt is inhibited
           SLVEN    => False);  --  0: Slave mode disabled.
      --    ADD          => <>,  --  XXX Irrelevant ???
      --    ABRMOD       => <>,  --  Irrelevant
      --    CPOL         : Boolean;  --  Irrelevant
      --    CPHA         : Boolean;  --  Irrelevant
      --    LBCL         : Boolean;  --  Irrelevant
      --    LBDL         : Boolean;  --  Irrelevant
      --    ADDM7        : Boolean;  --  Irrelevant
      --    DIS_NSS      : Boolean;  --  Irrelevant

      USART3.USART_CR3 :=
        (@ with delta
           TXFTCFG => 2#010#,  --  010: TXFIFO reaches 1/2 of its depth
           RXFTIE  => False,   --  0: Interrupt inhibited
           RXFTCFG => 2#010#,  --  010: Receive FIFO reaches 1/2 of its depth
           TCBGTIE => False,   --  0: Interrupt inhibited
           TXFTIE  => False,   --  0: Interrupt inhibited
           WUFIE   => False,   --  0: Interrupt inhibited
           WUS     => 2#00#,
           --  00: WUF active on address match (as defined by ADD[7:0] and
           --  ADDM7)
           DEM     => False,   --  0: DE function is disabled.
           DDRE    => False,
           --  0: DMA is not disabled in case of reception error. The
           --  corresponding error flag is set but RXNE is kept 0 preventing
           --  from overrun. As a consequence, the DMA request is not asserted,
           --  so the erroneous data is not transferred (no DMA request), but
           --  next correct received data is transferred (used for smartcard
           --  mode).
           OVRDIS  => False,
           --  0: Overrun Error Flag, ORE, is set when received data is not
           --  read before receiving new data.
           ONEBIT  => False,   --  0: Three sample bit method
           CTSIE   => False,   --  0: Interrupt is inhibited
           CTSE    => False,   --  0: CTS hardware flow control disabled
           RTSE    => False,   --  0: RTS hardware flow control disabled
           DMAT    => False,   --  1: DMA mode is enabled for transmission
           DMAR    => False,   --  1: DMA mode is enabled for reception
           SCEN    => False,   --  0: Smartcard mode disabled
           HDSEL   => False,   --  0: Half duplex mode is not selected
           IREN    => False,   --  0: IrDA disabled
           EIE     => False);  --  0: Interrupt inhibited
      --  SCARCNT     : A0B.Types.Unsigned_3;  --  Irrelevant
      --  DEP         : Boolean;  --  Irrelevant
      --  NACK        : Boolean;  --  Irrelevant
      --  IRLP        : Boolean;  --  Irrelevant

      USART3.USART_BRR.BRR := MPM.HW.Constants.USART3_BRR;

      --  USART3.USART_GTPR :=  --  Irrelevant

      USART3.USART_RTOR.RTO := RTO;

      --  USART3.USART_RQR :=  --  Irrelevant

      --  USART3.USART_ISR :=  --  Read-only

      --  USART3.USART_ICR :=  ...

      USART3.USART_PRESC.PRESCALER := 0;
   end Configure_USART3;

   ---------
   -- Get --
   ---------

   procedure Get
     (Code    : out A0B.Types.Unsigned_8;
      Error   : out Boolean;
      Timeout : out Boolean)
   is
      use type A0B.Types.Unsigned_9;

   begin
      Timeout := False;
      Error   := False;

      while not USART3.USART_ISR.RXFNE loop
         null;
      end loop;

      Code := A0B.Types.Unsigned_8 (USART3.USART_RDR.RDR and 16#FF#);

      while not USART3.USART_ISR.RXFNE and not USART3.USART_ISR.RTOF loop
         null;
      end loop;

      if USART3.USART_ISR.RTOF then
         Timeout := True;
         USART3.USART_ICR.RTOCF := True;
         --  Clear the receiver timeout flag
      end if;

      --  Error   := False;
      --  --  Error := USART3.USART_ISR.ORE;
      --  Timeout := False;
   end Get;

   ----------------
   -- Initialize --
   ----------------

   procedure Initialize is
   begin
      MPM.HW.RCC.Set_USART3_HSI16;
      MPM.HW.RCC.Enable_USART3;

      Configure_USART3;
      MPM.HW.Pin_Control.Configure_USART3_Pins;

      USART3.USART_CR1.UE := True;
      USART3.USART_CR1.RE := True;
      USART3.USART_CR1.TE := True;
   end Initialize;

   ---------
   -- Put --
   ---------

   procedure Put (Code : in A0B.Types.Unsigned_8) is
   begin
      while not USART3.USART_ISR.TXFNF loop
         null;
      end loop;

      USART3.USART_TDR.TDR := A0B.Types.Unsigned_9 (Code);
   end Put;

end MPM.HW.USART;
