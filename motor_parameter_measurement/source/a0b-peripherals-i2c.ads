--
--  Copyright (C) 2025-2026, Vadim Godunko <vgodunko@gmail.com>
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
--

--  This package provides definitions for the I2C peripheral registers of
--  the second generation of STM32 I2C peripherals, used on the following
--  microcontroller series:
--   * STM32G4 [RM0440]

pragma Ada_2022;

with A0B.Types;

package A0B.Peripherals.I2C
  with Pure, No_Elaboration_Code_All
is

   I2C_CR1_Offset      : constant := 16#00#;
   I2C_CR2_Offset      : constant := 16#04#;
   I2C_OAR1_Offset     : constant := 16#08#;
   I2C_OAR2_Offset     : constant := 16#0C#;
   I2C_TIMINGR_Offset  : constant := 16#10#;
   I2C_TIMEOUTR_Offset : constant := 16#14#;
   I2C_ISR_Offset      : constant := 16#18#;
   I2C_ICR_Offset      : constant := 16#1C#;
   I2C_PECR_Offset     : constant := 16#20#;
   I2C_RXDR_Offset     : constant := 16#24#;
   I2C_TXDR_Offset     : constant := 16#28#;

   -------------
   -- I2C_CR1 --
   -------------

   type I2C_CR1_Register is record
      Reserved_31_24 : A0B.Types.Reserved_8;
      PECEN          : Boolean;
      ALERTEN        : Boolean;
      SMBDEN         : Boolean;
      SMBHEN         : Boolean;
      GCEN           : Boolean;
      WUPEN          : Boolean;
      NOSTRETCH      : Boolean;
      SBC            : Boolean;
      RXDMAEN        : Boolean;
      TXDMAEN        : Boolean;
      Reserved_13    : A0B.Types.Reserved_1;
      ANFOFF         : Boolean;
      DNF            : A0B.Types.Unsigned_4;
      ERRIE          : Boolean;
      TCIE           : Boolean;
      STOPIE         : Boolean;
      NACKIE         : Boolean;
      ADDRIE         : Boolean;
      RXIE           : Boolean;
      TXIE           : Boolean;
      PE             : Boolean;
   end record with Size => 32;

   for I2C_CR1_Register use record
      PE             at 0 range 0 .. 0;
      TXIE           at 0 range 1 .. 1;
      RXIE           at 0 range 2 .. 2;
      ADDRIE         at 0 range 3 .. 3;
      NACKIE         at 0 range 4 .. 4;
      STOPIE         at 0 range 5 .. 5;
      TCIE           at 0 range 6 .. 6;
      ERRIE          at 0 range 7 .. 7;
      DNF            at 0 range 8 .. 11;
      ANFOFF         at 0 range 12 .. 12;
      Reserved_13    at 0 range 13 .. 13;
      TXDMAEN        at 0 range 14 .. 14;
      RXDMAEN        at 0 range 15 .. 15;
      SBC            at 0 range 16 .. 16;
      NOSTRETCH      at 0 range 17 .. 17;
      WUPEN          at 0 range 18 .. 18;
      GCEN           at 0 range 19 .. 19;
      SMBHEN         at 0 range 20 .. 20;
      SMBDEN         at 0 range 21 .. 21;
      ALERTEN        at 0 range 22 .. 22;
      PECEN          at 0 range 23 .. 23;
      Reserved_31_24 at 0 range 24 .. 31;
   end record;

   -------------
   -- I2C_CR2 --
   -------------

   type I2C_CR2_Register is record
      Reserved_31_27 : A0B.Types.Reserved_5;
      PECBYTE        : Boolean;
      AUTOEND        : Boolean;
      RELOAD         : Boolean;
      NBYTES         : A0B.Types.Unsigned_8;
      NACK           : Boolean;
      STOP           : Boolean;
      START          : Boolean;
      HEAD10R        : Boolean;
      ADD10          : Boolean;
      RD_WRN         : Boolean;
      SADD           : A0B.Types.Unsigned_10;
   end record with Size => 32;

   for I2C_CR2_Register use record
      SADD           at 0 range 0 .. 9;
      RD_WRN         at 0 range 10 .. 10;
      ADD10          at 0 range 11 .. 11;
      HEAD10R        at 0 range 12 .. 12;
      START          at 0 range 13 .. 13;
      STOP           at 0 range 14 .. 14;
      NACK           at 0 range 15 .. 15;
      NBYTES         at 0 range 16 .. 23;
      RELOAD         at 0 range 24 .. 24;
      AUTOEND        at 0 range 25 .. 25;
      PECBYTE        at 0 range 26 .. 26;
      Reserved_31_27 at 0 range 27 .. 31;
   end record;

   -------------
   -- I2C_ICR --
   -------------

   type I2C_ICR_Register is record
      Reserved_31_14 : A0B.Types.Reserved_18 := A0B.Types.Zero;
      ALERTCF        : Boolean               := False;
      TIMOUTCF       : Boolean               := False;
      PECCF          : Boolean               := False;
      OVRCF          : Boolean               := False;
      ARLOCF         : Boolean               := False;
      BERRCF         : Boolean               := False;
      Reserved_7_6   : A0B.Types.Reserved_2  := A0B.Types.Zero;
      STOPCF         : Boolean               := False;
      NACKCF         : Boolean               := False;
      ADDRCF         : Boolean               := False;
      Reserved_2_0   : A0B.Types.Reserved_3  := A0B.Types.Zero;
   end record with Size => 32;

   for I2C_ICR_Register use record
      Reserved_2_0   at 0 range 0 .. 2;
      ADDRCF         at 0 range 3 .. 3;
      NACKCF         at 0 range 4 .. 4;
      STOPCF         at 0 range 5 .. 5;
      Reserved_7_6   at 0 range 6 .. 7;
      BERRCF         at 0 range 8 .. 8;
      ARLOCF         at 0 range 9 .. 9;
      OVRCF          at 0 range 10 .. 10;
      PECCF          at 0 range 11 .. 11;
      TIMOUTCF       at 0 range 12 .. 12;
      ALERTCF        at 0 range 13 .. 13;
      Reserved_31_14 at 0 range 14 .. 31;
   end record;

   -------------
   -- I2C_ISR --
   -------------

   type I2C_ISR_Register is record
      Reserved_31_24 : A0B.Types.Reserved_8;
      ADDCODE        : A0B.Types.Unsigned_7;
      DIR            : Boolean;
      BUSY           : Boolean;
      Reserved_14    : A0B.Types.Reserved_1;
      ALERT          : Boolean;
      TIMEOUT        : Boolean;
      PECERR         : Boolean;
      OVR            : Boolean;
      ARLO           : Boolean;
      BERR           : Boolean;
      TCR            : Boolean;
      TC             : Boolean;
      STOPF          : Boolean;
      NACKF          : Boolean;
      ADDR           : Boolean;
      RXNE           : Boolean;
      TXIS           : Boolean;
      TXE            : Boolean;
   end record with Size => 32;

   for I2C_ISR_Register use record
      TXE            at 0 range 0 .. 0;
      TXIS           at 0 range 1 .. 1;
      RXNE           at 0 range 2 .. 2;
      ADDR           at 0 range 3 .. 3;
      NACKF          at 0 range 4 .. 4;
      STOPF          at 0 range 5 .. 5;
      TC             at 0 range 6 .. 6;
      TCR            at 0 range 7 .. 7;
      BERR           at 0 range 8 .. 8;
      ARLO           at 0 range 9 .. 9;
      OVR            at 0 range 10 .. 10;
      PECERR         at 0 range 11 .. 11;
      TIMEOUT        at 0 range 12 .. 12;
      ALERT          at 0 range 13 .. 13;
      Reserved_14    at 0 range 14 .. 14;
      BUSY           at 0 range 15 .. 15;
      DIR            at 0 range 16 .. 16;
      ADDCODE        at 0 range 17 .. 23;
      Reserved_31_24 at 0 range 24 .. 31;
   end record;

   --------------
   -- I2C_OAR1 --
   --------------

   type I2C_OAR1_Register is record
      Reserved_31_16 : A0B.Types.Reserved_16;
      OA1EN          : Boolean;
      Reserved_14_11 : A0B.Types.Reserved_4;
      OA1MODE        : Boolean;
      OA1            : A0B.Types.Unsigned_10;
   end record with Size => 32;

   for I2C_OAR1_Register use record
      OA1            at 0 range 0 .. 9;
      OA1MODE        at 0 range 10 .. 10;
      Reserved_14_11 at 0 range 11 .. 14;
      OA1EN          at 0 range 15 .. 15;
      Reserved_31_16 at 0 range 16 .. 31;
   end record;

   --------------
   -- I2C_OAR2 --
   --------------

   type I2C_OAR2_Register is record
      Reserved_31_16 : A0B.Types.Reserved_16;
      OA2EN          : Boolean;
      Reserved_14_11 : A0B.Types.Reserved_4;
      OA2MSK         : A0B.Types.Unsigned_3;
      OA2            : A0B.Types.Unsigned_7;
      Reserved_0     : A0B.Types.Reserved_1;
   end record with Size => 32;

   for I2C_OAR2_Register use record
      Reserved_0     at 0 range 0 .. 0;
      OA2            at 0 range 1 .. 7;
      OA2MSK         at 0 range 8 .. 10;
      Reserved_14_11 at 0 range 11 .. 14;
      OA2EN          at 0 range 15 .. 15;
      Reserved_31_16 at 0 range 16 .. 31;
   end record;

   --------------
   -- I2C_PECR --
   --------------

   type I2C_PECR_Register is record
      Reserved_31_8 : A0B.Types.Reserved_24;
      PEC           : A0B.Types.Unsigned_8;
   end record with Size => 32;

   for I2C_PECR_Register use record
      PEC           at 0 range 0 .. 7;
      Reserved_31_8 at 0 range 8 .. 31;
   end record;

   --------------
   -- I2C_RXDR --
   --------------

   type I2C_RXDR_Register is record
      Reserved_31_8 : A0B.Types.Reserved_24;
      RXDATA        : A0B.Types.Unsigned_8;
   end record with Size => 32;

   for I2C_RXDR_Register use record
      RXDATA        at 0 range 0 .. 7;
      Reserved_31_8 at 0 range 8 .. 31;
   end record;

   ------------------
   -- I2C_TIMEOUTR --
   ------------------

   type I2C_TIMEOUTR_Register is record
      TEXTEN         : Boolean;
      Reserved_30_28 : A0B.Types.Reserved_3;
      TIMEOUTB       : A0B.Types.Unsigned_12;
      TIMOUTEN       : Boolean;
      Reserved_14_13 : A0B.Types.Reserved_2;
      TIDLE          : Boolean;
      TIMEOUTA       : A0B.Types.Unsigned_12;
   end record with Size => 32;

   for I2C_TIMEOUTR_Register use record
      TIMEOUTA       at 0 range 0 .. 11;
      TIDLE          at 0 range 12 .. 12;
      Reserved_14_13 at 0 range 13 .. 14;
      TIMOUTEN       at 0 range 15 .. 15;
      TIMEOUTB       at 0 range 16 .. 27;
      Reserved_30_28 at 0 range 28 .. 30;
      TEXTEN         at 0 range 31 .. 31;
   end record;

   --------------
   -- I2C_TXDR --
   --------------

   type I2C_TXDR_Register is record
      Reserved_31_8 : A0B.Types.Reserved_24 := A0B.Types.Zero;
      TXDATA        : A0B.Types.Unsigned_8;
   end record with Size => 32;

   for I2C_TXDR_Register use record
      TXDATA        at 0 range 0 .. 7;
      Reserved_31_8 at 0 range 8 .. 31;
   end record;

   -----------------
   -- I2C_TIMINGR --
   -----------------

   type I2C_TIMINGR_Register is record
      PRESC          : A0B.Types.Unsigned_4;
      Reserved_27_24 : A0B.Types.Reserved_4;
      SCLDEL         : A0B.Types.Unsigned_4;
      SDADEL         : A0B.Types.Unsigned_4;
      SCLH           : A0B.Types.Unsigned_8;
      SCLL           : A0B.Types.Unsigned_8;
   end record with Size => 32;

   for I2C_TIMINGR_Register use record
      SCLL           at 0 range 0 .. 7;
      SCLH           at 0 range 8 .. 15;
      SDADEL         at 0 range 16 .. 19;
      SCLDEL         at 0 range 20 .. 23;
      Reserved_27_24 at 0 range 24 .. 27;
      PRESC          at 0 range 28 .. 31;
   end record;

   ---------
   -- I2C --
   ---------

   type I2C_Registers is record
      I2C_CR1      : I2C_CR1_Register      with Volatile, Full_Access_Only;
      I2C_CR2      : I2C_CR2_Register      with Volatile, Full_Access_Only;
      I2C_OAR1     : I2C_OAR1_Register     with Volatile, Full_Access_Only;
      I2C_OAR2     : I2C_OAR2_Register     with Volatile, Full_Access_Only;
      I2C_TIMINGR  : I2C_TIMINGR_Register  with Volatile, Full_Access_Only;
      I2C_TIMEOUTR : I2C_TIMEOUTR_Register with Volatile, Full_Access_Only;
      I2C_ISR      : I2C_ISR_Register      with Volatile, Full_Access_Only;
      I2C_ICR      : I2C_ICR_Register      with Volatile, Full_Access_Only;
      I2C_PECR     : I2C_PECR_Register     with Volatile, Full_Access_Only;
      I2C_RXDR     : I2C_RXDR_Register     with Volatile, Full_Access_Only;
      I2C_TXDR     : I2C_TXDR_Register     with Volatile, Full_Access_Only;
   end record;

   for I2C_Registers use record
      I2C_CR1      at I2C_CR1_Offset      range 0 .. 31;
      I2C_CR2      at I2C_CR2_Offset      range 0 .. 31;
      I2C_OAR1     at I2C_OAR1_Offset     range 0 .. 31;
      I2C_OAR2     at I2C_OAR2_Offset     range 0 .. 31;
      I2C_TIMINGR  at I2C_TIMINGR_Offset  range 0 .. 31;
      I2C_TIMEOUTR at I2C_TIMEOUTR_Offset range 0 .. 31;
      I2C_ISR      at I2C_ISR_Offset      range 0 .. 31;
      I2C_ICR      at I2C_ICR_Offset      range 0 .. 31;
      I2C_PECR     at I2C_PECR_Offset     range 0 .. 31;
      I2C_RXDR     at I2C_RXDR_Offset     range 0 .. 31;
      I2C_TXDR     at I2C_TXDR_Offset     range 0 .. 31;
   end record;

end A0B.Peripherals.I2C;
