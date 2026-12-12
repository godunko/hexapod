--
--  Copyright (C) 2025-2026, Vadim Godunko <vgodunko@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
--

--  This package provides definitions for the USART peripheral registers of
--  the third generation of STM32 USART peripherals, used on the following
--  microcontroller series:
--   * STM32G4 [RM0440]

pragma Ada_2022;

with A0B.Types;

package A0B.Peripherals.USART
  with Pure, No_Elaboration_Code_All
is

   USART_CR1_Offset   : constant := 16#00#;
   USART_CR2_Offset   : constant := 16#04#;
   USART_CR3_Offset   : constant := 16#08#;
   USART_BRR_Offset   : constant := 16#0C#;
   USART_GTPR_Offset  : constant := 16#10#;
   USART_RTOR_Offset  : constant := 16#14#;
   USART_RQR_Offset   : constant := 16#18#;
   USART_ISR_Offset   : constant := 16#1C#;
   USART_ICR_Offset   : constant := 16#20#;
   USART_RDR_Offset   : constant := 16#24#;
   USART_TDR_Offset   : constant := 16#28#;
   USART_PRESC_Offset : constant := 16#2C#;

   ---------------
   -- USART_BRR --
   ---------------

   type USART_BRR_Register is record
      Reserved_16_31 : A0B.Types.Reserved_16;
      BRR            : A0B.Types.Unsigned_16;
   end record with Size => 32;

   for USART_BRR_Register use record
      BRR            at 0 range 0 .. 15;
      Reserved_16_31 at 0 range 16 .. 31;
   end record;

   ---------------
   -- USART_CR1 --
   ---------------

   type USART_CR1_Register is record
      RXFFIE  : Boolean;
      TXFEIE  : Boolean;
      FIFOEN  : Boolean;
      M1      : A0B.Types.Unsigned_1;
      EOBIE   : Boolean;
      RTOIE   : Boolean;
      DEAT    : A0B.Types.Unsigned_5;
      DEDT    : A0B.Types.Unsigned_5;
      OVER8   : Boolean;
      CMIE    : Boolean;
      MME     : Boolean;
      M0      : A0B.Types.Unsigned_1;
      WAKE    : Boolean;
      PCE     : Boolean;
      PS      : Boolean;
      PEIE    : Boolean;
      TXFNFIE : Boolean;
      TCIE    : Boolean;
      RXFNEIE : Boolean;
      IDLEIE  : Boolean;
      TE      : Boolean;
      RE      : Boolean;
      UESM    : Boolean;
      UE      : Boolean;
   end record with Size => 32;

   for USART_CR1_Register use record
      UE      at 0 range 0 .. 0;
      UESM    at 0 range 1 .. 1;
      RE      at 0 range 2 .. 2;
      TE      at 0 range 3 .. 3;
      IDLEIE  at 0 range 4 .. 4;
      RXFNEIE at 0 range 5 .. 5;
      TCIE    at 0 range 6 .. 6;
      TXFNFIE at 0 range 7 .. 7;
      PEIE    at 0 range 8 .. 8;
      PS      at 0 range 9 .. 9;
      PCE     at 0 range 10 .. 10;
      WAKE    at 0 range 11 .. 11;
      M0      at 0 range 12 .. 12;
      MME     at 0 range 13 .. 13;
      CMIE    at 0 range 14 .. 14;
      OVER8   at 0 range 15 .. 15;
      DEDT    at 0 range 16 .. 20;
      DEAT    at 0 range 21 .. 25;
      RTOIE   at 0 range 26 .. 26;
      EOBIE   at 0 range 27 .. 27;
      M1      at 0 range 28 .. 28;
      FIFOEN  at 0 range 29 .. 29;
      TXFEIE  at 0 range 30 .. 30;
      RXFFIE  at 0 range 31 .. 31;
   end record;

   ---------------
   -- USART_CR2 --
   ---------------

   type USART_CR2_Register is record
      ADD          : A0B.Types.Unsigned_8;
      RTOEN        : Boolean;
      ABRMOD       : A0B.Types.Unsigned_2;
      ABREN        : Boolean;
      MSBFIRST     : Boolean;
      DATAINV      : Boolean;
      TXINV        : Boolean;
      RXINV        : Boolean;
      SWAP         : Boolean;
      LINEN        : Boolean;
      STOP         : A0B.Types.Unsigned_2;
      CLKEN        : Boolean;
      CPOL         : Boolean;
      CPHA         : Boolean;
      LBCL         : Boolean;
      Reserved_7   : A0B.Types.Reserved_1;
      LBDIE        : Boolean;
      LBDL         : Boolean;
      ADDM7        : Boolean;
      DIS_NSS      : Boolean;
      Reserved_2_1 : A0B.Types.Reserved_2;
      SLVEN        : Boolean;
   end record with Size => 32;

   for USART_CR2_Register use record
      SLVEN        at 0 range 0 .. 0;
      Reserved_2_1 at 0 range 1 .. 2;
      DIS_NSS      at 0 range 3 .. 3;
      ADDM7        at 0 range 4 .. 4;
      LBDL         at 0 range 5 .. 5;
      LBDIE        at 0 range 6 .. 6;
      Reserved_7   at 0 range 7 .. 7;
      LBCL         at 0 range 8 .. 8;
      CPHA         at 0 range 9 .. 9;
      CPOL         at 0 range 10 .. 10;
      CLKEN        at 0 range 11 .. 11;
      STOP         at 0 range 12 .. 13;
      LINEN        at 0 range 14 .. 14;
      SWAP         at 0 range 15 .. 15;
      RXINV        at 0 range 16 .. 16;
      TXINV        at 0 range 17 .. 17;
      DATAINV      at 0 range 18 .. 18;
      MSBFIRST     at 0 range 19 .. 19;
      ABREN        at 0 range 20 .. 20;
      ABRMOD       at 0 range 21 .. 22;
      RTOEN        at 0 range 23 .. 23;
      ADD          at 0 range 24 .. 31;
   end record;

   ---------------
   -- USART_CR3 --
   ---------------

   type USART_CR3_Register is record
      TXFTCFG     : A0B.Types.Unsigned_3;
      RXFTIE      : Boolean;
      RXFTCFG     : A0B.Types.Unsigned_3;
      TCBGTIE     : Boolean;
      TXFTIE      : Boolean;
      WUFIE       : Boolean;
      WUS         : A0B.Types.Unsigned_2;
      SCARCNT     : A0B.Types.Unsigned_3;
      Reserved_16 : A0B.Types.Reserved_1;
      DEP         : Boolean;
      DEM         : Boolean;
      DDRE        : Boolean;
      OVRDIS      : Boolean;
      ONEBIT      : Boolean;
      CTSIE       : Boolean;
      CTSE        : Boolean;
      RTSE        : Boolean;
      DMAT        : Boolean;
      DMAR        : Boolean;
      SCEN        : Boolean;
      NACK        : Boolean;
      HDSEL       : Boolean;
      IRLP        : Boolean;
      IREN        : Boolean;
      EIE         : Boolean;
   end record with Size => 32;

   for USART_CR3_Register use record
      EIE         at 0 range 0 .. 0;
      IREN        at 0 range 1 .. 1;
      IRLP        at 0 range 2 .. 2;
      HDSEL       at 0 range 3 .. 3;
      NACK        at 0 range 4 .. 4;
      SCEN        at 0 range 5 .. 5;
      DMAR        at 0 range 6 .. 6;
      DMAT        at 0 range 7 .. 7;
      RTSE        at 0 range 8 .. 8;
      CTSE        at 0 range 9 .. 9;
      CTSIE       at 0 range 10 .. 10;
      ONEBIT      at 0 range 11 .. 11;
      OVRDIS      at 0 range 12 .. 12;
      DDRE        at 0 range 13 .. 13;
      DEM         at 0 range 14 .. 14;
      DEP         at 0 range 15 .. 15;
      Reserved_16 at 0 range 16 .. 16;
      SCARCNT     at 0 range 17 .. 19;
      WUS         at 0 range 20 .. 21;
      WUFIE       at 0 range 22 .. 22;
      TXFTIE      at 0 range 23 .. 23;
      TCBGTIE     at 0 range 24 .. 24;
      RXFTCFG     at 0 range 25 .. 27;
      RXFTIE      at 0 range 28 .. 28;
      TXFTCFG     at 0 range 29 .. 31;
   end record;

   ----------------
   -- USART_GTPR --
   ----------------

   type USART_GTPR_Register is record
      Reserved_16_31 : A0B.Types.Reserved_16;
      GT             : A0B.Types.Unsigned_8;
      PSC            : A0B.Types.Unsigned_8;
   end record with Size => 32;

   for USART_GTPR_Register use record
      PSC            at 0 range 0 .. 7;
      GT             at 0 range 8 .. 15;
      Reserved_16_31 at 0 range 16 .. 31;
   end record;

   ---------------
   -- USART_ICR --
   ---------------

   type USART_ICR_Register is record
      Reserved_21_31 : A0B.Types.Reserved_11;
      WUCF           : Boolean;
      Reserved_18_19 : A0B.Types.Reserved_2;
      CMCF           : Boolean;
      Reserved_14_16 : A0B.Types.Reserved_3;
      UDRCF          : Boolean;
      EOBCF          : Boolean;
      RTOCF          : Boolean;
      Reserved_10    : A0B.Types.Reserved_1;
      CTSCF          : Boolean;
      LBDCF          : Boolean;
      TCBGTCF        : Boolean;
      TCCF           : Boolean;
      TXFECF         : Boolean;
      IDLECF         : Boolean;
      ORECF          : Boolean;
      NECF           : Boolean;
      FECF           : Boolean;
      PECF           : Boolean;
   end record with Size => 32;

   for USART_ICR_Register use record
      PECF           at 0 range 0 .. 0;
      FECF           at 0 range 1 .. 1;
      NECF           at 0 range 2 .. 2;
      ORECF          at 0 range 3 .. 3;
      IDLECF         at 0 range 4 .. 4;
      TXFECF         at 0 range 5 .. 5;
      TCCF           at 0 range 6 .. 6;
      TCBGTCF        at 0 range 7 .. 7;
      LBDCF          at 0 range 8 .. 8;
      CTSCF          at 0 range 9 .. 9;
      Reserved_10    at 0 range 10 .. 10;
      RTOCF          at 0 range 11 .. 11;
      EOBCF          at 0 range 12 .. 12;
      UDRCF          at 0 range 13 .. 13;
      Reserved_14_16 at 0 range 14 .. 16;
      CMCF           at 0 range 17 .. 17;
      Reserved_18_19 at 0 range 18 .. 19;
      WUCF           at 0 range 20 .. 20;
      Reserved_21_31 at 0 range 21 .. 31;
   end record;

   ---------------
   -- USART_ISR --
   ---------------

   type USART_ISR_Register is record
      Reserved_28_31 : A0B.Types.Reserved_4;
      TXFT           : Boolean;
      RXFT           : Boolean;
      TCBGT          : Boolean;
      RXFF           : Boolean;
      TXFE           : Boolean;
      REACK          : Boolean;
      TEACK          : Boolean;
      WUF            : Boolean;
      RWU            : Boolean;
      SBKF           : Boolean;
      CMF            : Boolean;
      BUSY           : Boolean;
      ABRF           : Boolean;
      ABRE           : Boolean;
      UDR            : Boolean;
      EOBF           : Boolean;
      RTOF           : Boolean;
      CTS            : Boolean;
      CTSIF          : Boolean;
      LBDF           : Boolean;
      TXFNF          : Boolean;
      TC             : Boolean;
      RXFNE          : Boolean;
      IDLE           : Boolean;
      ORE            : Boolean;
      NE             : Boolean;
      FE             : Boolean;
      PE             : Boolean;
   end record with Size => 32;

   for USART_ISR_Register use record
      PE             at 0 range 0 .. 0;
      FE             at 0 range 1 .. 1;
      NE             at 0 range 2 .. 2;
      ORE            at 0 range 3 .. 3;
      IDLE           at 0 range 4 .. 4;
      RXFNE          at 0 range 5 .. 5;
      TC             at 0 range 6 .. 6;
      TXFNF          at 0 range 7 .. 7;
      LBDF           at 0 range 8 .. 8;
      CTSIF          at 0 range 9 .. 9;
      CTS            at 0 range 10 .. 10;
      RTOF           at 0 range 11 .. 11;
      EOBF           at 0 range 12 .. 12;
      UDR            at 0 range 13 .. 13;
      ABRE           at 0 range 14 .. 14;
      ABRF           at 0 range 15 .. 15;
      BUSY           at 0 range 16 .. 16;
      CMF            at 0 range 17 .. 17;
      SBKF           at 0 range 18 .. 18;
      RWU            at 0 range 19 .. 19;
      WUF            at 0 range 20 .. 20;
      TEACK          at 0 range 21 .. 21;
      REACK          at 0 range 22 .. 22;
      TXFE           at 0 range 23 .. 23;
      RXFF           at 0 range 24 .. 24;
      TCBGT          at 0 range 25 .. 25;
      RXFT           at 0 range 26 .. 26;
      TXFT           at 0 range 27 .. 27;
      Reserved_28_31 at 0 range 28 .. 31;
   end record;

   -----------------
   -- USART_PRESC --
   -----------------

   type USART_PRESC_Register is record
      Reserved_4_31 : A0B.Types.Reserved_28;
      PRESCALER     : A0B.Types.Unsigned_4;
   end record with Size => 32;

   for USART_PRESC_Register use record
      PRESCALER     at 0 range 0 .. 3;
      Reserved_4_31 at 0 range 4 .. 31;
   end record;

   ---------------
   -- USART_RDR --
   ---------------

   type USART_RDR_Register is record
      Reserved_9_31 : A0B.Types.Reserved_23;
      RDR           : A0B.Types.Unsigned_9;
   end record with Size => 32;

   for USART_RDR_Register use record
      RDR           at 0 range 0 .. 8;
      Reserved_9_31 at 0 range 9 .. 31;
   end record;

   ---------------
   -- USART_RQR --
   ---------------

   type USART_RQR_Register is record
      Reserved_5_31 : A0B.Types.Reserved_27;
      TXFRQ         : Boolean;
      RXFRQ         : Boolean;
      MMRQ          : Boolean;
      SBKRQ         : Boolean;
      ABRRQ         : Boolean;
   end record with Size => 32;

   for USART_RQR_Register use record
      ABRRQ         at 0 range 0 .. 0;
      SBKRQ         at 0 range 1 .. 1;
      MMRQ          at 0 range 2 .. 2;
      RXFRQ         at 0 range 3 .. 3;
      TXFRQ         at 0 range 4 .. 4;
      Reserved_5_31 at 0 range 5 .. 31;
   end record;

   ----------------
   -- USART_RTOR --
   ----------------

   type USART_RTOR_Register is record
      BLEN : A0B.Types.Unsigned_8;
      RTO  : A0B.Types.Unsigned_24;
   end record with Size => 32;

   for USART_RTOR_Register use record
      RTO  at 0 range 0 .. 23;
      BLEN at 0 range 24 .. 31;
   end record;

   ---------------
   -- USART_TDR --
   ---------------

   type USART_TDR_Register is record
      Reserved_9_31 : A0B.Types.Reserved_23;
      TDR           : A0B.Types.Unsigned_9;
   end record with Size => 32;

   for USART_TDR_Register use record
      TDR           at 0 range 0 .. 8;
      Reserved_9_31 at 0 range 9 .. 31;
   end record;

   -----------
   -- USART --
   -----------

   type USART_Registers is record
      USART_CR1   : USART_CR1_Register  with Volatile, Full_Access_Only;
      USART_CR2   : USART_CR2_Register  with Volatile, Full_Access_Only;
      USART_CR3   : USART_CR3_Register  with Volatile, Full_Access_Only;
      USART_BRR   : USART_BRR_Register  with Volatile, Full_Access_Only;
      USART_GTPR  : USART_GTPR_Register with Volatile, Full_Access_Only;
      USART_RTOR  : USART_RTOR_Register with Volatile, Full_Access_Only;
      USART_RQR   : USART_RQR_Register  with Volatile, Full_Access_Only;
      USART_ISR   : USART_ISR_Register  with Volatile, Full_Access_Only;
      USART_ICR   : USART_ICR_Register  with Volatile, Full_Access_Only;
      USART_RDR   : USART_RDR_Register  with Volatile, Full_Access_Only;
      USART_TDR   : USART_TDR_Register  with Volatile, Full_Access_Only;
      USART_PRESC : USART_PRESC_Register with Volatile, Full_Access_Only;
   end record;

   for USART_Registers use record
      USART_CR1   at USART_CR1_Offset  range 0 .. 31;
      USART_CR2   at USART_CR2_Offset  range 0 .. 31;
      USART_CR3   at USART_CR3_Offset  range 0 .. 31;
      USART_BRR   at USART_BRR_Offset  range 0 .. 31;
      USART_GTPR  at USART_GTPR_Offset range 0 .. 31;
      USART_RTOR  at USART_RTOR_Offset range 0 .. 31;
      USART_RQR   at USART_RQR_Offset  range 0 .. 31;
      USART_ISR   at USART_ISR_Offset  range 0 .. 31;
      USART_ICR   at USART_ICR_Offset  range 0 .. 31;
      USART_RDR   at USART_RDR_Offset  range 0 .. 31;
      USART_TDR   at USART_TDR_Offset  range 0 .. 31;
      USART_PRESC at USART_PRESC_Offset range 0 .. 31;
   end record;

end A0B.Peripherals.USART;
