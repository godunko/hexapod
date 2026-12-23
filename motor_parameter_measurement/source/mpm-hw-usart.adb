--
--  Copyright (C) 2026, Vadim Godunko
--
--  SPDX-License-Identifier: Apache-2.0
--

pragma Ada_2022;

with A0B.ARMv7M.NVIC_Utilities;
with A0B.Peripherals.DMA;
with A0B.Peripherals.USART;
with A0B.STM32G4.Interrupts;
with A0B.STM32G4.Peripherals.RCC;
with A0B.Storage;

with MPM.HW.Constants;
with MPM.HW.Pin_Control;
with MPM.HW.RCC;

package body MPM.HW.USART is

   USART3 : A0B.Peripherals.USART.USART_Registers
     with Import, Address => A0B.STM32G4.Peripherals.USART3_Base;
   DMA1   : A0B.Peripherals.DMA.DMA_Registers
     with Import, Address => A0B.STM32G4.Peripherals.DMA1_Base;
   --  DMA1 channel 1 and DMAMUX channel 0, dedicated to USART3 TX.
   DMAMUX : A0B.Types.Unsigned_32
     with Import, Volatile_Full_Access,
          Address => A0B.STM32G4.Peripherals.DMAMUX_Base;
   --  DMAMUX register definitions are not yet available.

   TX_Channel : constant A0B.Peripherals.DMA.DMA_Channel := 1;

   RTO        : constant := 115_200 * 50 / 1000;  --  50 ms

   type Queue_Index is mod 16;

   type Input_Array is array (Queue_Index) of uTUI.Terminal.Input_Token
     with Volatile_Components;

   Queue   : Input_Array := [others => <>];
   Head    : Queue_Index := 0 with Atomic;
   Tail    : Queue_Index := 0 with Atomic;
   Pending : uTUI.Terminal.Input_Token := (others => <>);

   Input_Callback  : A0B.Callbacks.Callback;
   Output_Callback : A0B.Callbacks.Callback;

   procedure DMA1_CH1_Handler
     with Export, Convention => C, External_Name => "DMA1_CH1_Handler";

   procedure USART3_Handler
     with Export, Convention => C, External_Name => "USART3_Handler";

   procedure Enqueue (Item : uTUI.Terminal.Input_Token);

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
           RTOIE   => True,
           --  1: USART interrupt generated when the RTOF bit is set in the
           --  USART_ISR register.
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
           RXFTIE  => True,
           --  1: USART interrupt generated when Receive FIFO reaches the
           --  threshold programmed in RXFTCFG.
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

   ----------------------
   -- DMA1_CH1_Handler --
   ----------------------

   procedure DMA1_CH1_Handler is
      Status : constant A0B.Peripherals.DMA.DMA_ISR_Register :=
        DMA1.DMA_ISR;

   begin
      DMA1.Channel (TX_Channel).DMA_CCR.EN := False;
      USART3.USART_CR3.DMAT := False;

      DMA1.DMA_IFCR :=
        (Channel =>
           [TX_Channel => (CGIF => True, others => False),
            others     => (others => False)]);

      if Status.Channel (TX_Channel).TCIF then
         A0B.Callbacks.Emit (Output_Callback);
      end if;
   end DMA1_CH1_Handler;

   -------------
   -- Enqueue --
   -------------

   procedure Enqueue (Item : uTUI.Terminal.Input_Token) is
   begin
      Queue (Tail) := Item;
      Tail         := @ + 1;
   end Enqueue;

   ---------
   -- Get --
   ---------

   function Get return uTUI.Terminal.Input_Token is
      Result : uTUI.Terminal.Input_Token :=
        (Code     => uTUI.Code_Unit'Last,
         Has_Code => False,
         Error    => False,
         Timeout  => False,
         others   => <>);

   begin
      if Head /= Tail then
         Result := Queue (Head);
         Head   := @ + 1;
      end if;

      return Result;
   end Get;

   ----------------
   -- Initialize --
   ----------------

   procedure Initialize is
   begin
      MPM.HW.RCC.Set_USART3_HSI16;
      MPM.HW.RCC.Enable_USART3;

      A0B.STM32G4.Peripherals.RCC.RCC_AHB1ENR.DMA1EN    := True;
      A0B.STM32G4.Peripherals.RCC.RCC_AHB1ENR.DMAMUX1EN := True;

      declare
         Clock_Readback : constant
           A0B.STM32G4.Peripherals.RCC.RCC_AHB1ENR_Register :=
             A0B.STM32G4.Peripherals.RCC.RCC_AHB1ENR with Unreferenced;

      begin
         null;
      end;

      DMAMUX := 29; -- USART3_TX
      DMA1.Channel (TX_Channel).DMA_CPAR.PA :=
        A0B.Storage.As_Address (USART3.USART_TDR'Address);

      A0B.ARMv7M.NVIC_Utilities.Clear_Pending
        (A0B.STM32G4.Interrupts.DMA1_CH1);
      A0B.ARMv7M.NVIC_Utilities.Enable_Interrupt
        (A0B.STM32G4.Interrupts.DMA1_CH1);

      Configure_USART3;
      MPM.HW.Pin_Control.Configure_USART3_Pins;

      USART3.USART_CR1.UE := True;
      USART3.USART_CR1.RE := True;
      USART3.USART_CR1.TE := True;

      A0B.ARMv7M.NVIC_Utilities.Clear_Pending
        (A0B.STM32G4.Interrupts.USART3);
      A0B.ARMv7M.NVIC_Utilities.Enable_Interrupt
        (A0B.STM32G4.Interrupts.USART3);
   end Initialize;

   ---------
   -- Put --
   ---------

   procedure Put
     (Buffer      : aliased uTUI.Code_Unit_Array;
      Last        : uTUI.Natural_32;
      On_Finished : A0B.Callbacks.Callback) is
   begin
      if Last < Buffer'First then
         A0B.Callbacks.Emit (On_Finished);

         return;
      end if;

      Output_Callback := On_Finished;

      DMA1.Channel (TX_Channel).DMA_CMAR.MA :=
        A0B.Storage.As_Address (Buffer (Buffer'First)'Address);
      DMA1.Channel (TX_Channel).DMA_CNDTR.NDT :=
        A0B.Types.Unsigned_16 (Last - Buffer'First + 1);
      DMA1.Channel (TX_Channel).DMA_CCR :=
        (@ with delta
           MEM2MEM => False,
           PL      => A0B.Peripherals.DMA.Low,
           MSIZE   => A0B.Peripherals.DMA.Byte,
           PSIZE   => A0B.Peripherals.DMA.Byte,
           MINC    => True,
           PINC    => False,
           CIRC    => False,
           DIR     => True,
           TEIE    => True,
           HTIE    => False,
           TCIE    => True,
           EN      => False);
      USART3.USART_CR3.DMAT := True;
      DMA1.Channel (TX_Channel).DMA_CCR.EN := True;
   end Put;

   ------------------------
   -- Set_Input_Callback --
   ------------------------

   procedure Set_Input_Callback (Callback : A0B.Callbacks.Callback) is
   begin
      Input_Callback := Callback;
   end Set_Input_Callback;

   --------------------
   -- USART3_Handler --
   --------------------

   procedure USART3_Handler is
      use type A0B.Types.Unsigned_9;

      --  RTOF does not identify a boundary inside the FIFO. The interrupt
      --  must be serviced before another byte arrives after the timeout.

      Code : A0B.Types.Unsigned_8;

   begin
      --  First, read all available bytes from the USART FIFO.

      while USART3.USART_ISR.RXFNE loop
         Code := A0B.Types.Unsigned_8 (USART3.USART_RDR.RDR and 16#FF#);

         if Pending.Has_Code then
            Enqueue (Pending);
         end if;

         Pending :=
           (Code     => uTUI.Code_Unit (Code),
            Has_Code => True,
            Error    => False,
            Timeout  => False,
            others   => <>);
      end loop;

      --  Now, handle the timeout condition if it occurred; otherwise, check
      --  if the queue is half full.

      if USART3.USART_ISR.RTOF then
         USART3.USART_ICR := (RTOCF => True, others => <>);

         if Pending.Has_Code then
            Pending.Timeout := True;
            Enqueue (Pending);
            Pending := (others => <>);

            A0B.Callbacks.Emit (Input_Callback);
         end if;

      elsif Tail - Head >= Queue_Index (Queue'Length / 2) then
         A0B.Callbacks.Emit (Input_Callback);
      end if;
   end USART3_Handler;

end MPM.HW.USART;
