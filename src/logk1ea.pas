//
//Copyright Larry Tyree, N6TR, 2011,2012,2013,2014,2015.
//
//This file is part of TR log for linux.
//
//TR log for linux is free software: you can redistribute it and/or
//modify it under the terms of the GNU General Public License as
//published by the Free Software Foundation, either version 2 of the
//License, or (at your option) any later version.
//
//TR log for linux is distributed in the hope that it will be useful,
//but WITHOUT ANY WARRANTY; without even the implied warranty of
//MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
//GNU General Public License for more details.
//
//You should have received a copy of the GNU General
//    Public License along with TR log for linux.  If not, see
//<http://www.gnu.org/licenses/>.
//

UNIT LogK1EA;
{$mode objfpc}

{$V-}

INTERFACE

USES LogGrid, Dos, trCrt, SlowTree, Tree, communication, beep, foot, radio,
     keyerard, keyerk1ea,keyerwin,keyers,so2r,keyeryccc,footyccc,footArd,rig,
     scorereporter,sockets;

CONST
    RadioCommandBufferSize = 100;

  DaysPerMonth : ARRAY [1..12] of SHORTINT =
                        (031,028,031,030,031,030,031,031,030,031,030,031);

  DaysPerYear : ARRAY [1..12] of INTEGER =
                        (031,059,090,120,151,181,212,243,273,304,334,365);

  DaysPerLeapYear: ARRAY [1..12] OF INTEGER =
                        (031,060,091,121,152,182,213,244,274,305,335,366);

  SecsPerYear:     LONGINT = 31536000;
  SecsPerLeapYear: LONGINT = 31622400;
  SecsPerDay:      LONGINT = 86400;
  SecsPerHour:     INTEGER = 3600;
  SecsPerMinute:   INTEGER = 60;


{ Parallel port bit assignments:  (Bits are shown 0 to 7.  0 = LSB)

  Pin     Port    Bit    Description
  ---     ----    ---    -----------
C  1     Base+2    0     Input/Output - Output to emitters of transistors.
D  2     Base+0    0     Output - Band bit 0 or DVK Clear
D  3     Base+0    1     Output - DVK #1
D  4     Base+0    2     Output - DVK #2
D  5     Base+0    3     Output - DVK #3 or WX0B SO2R Stereo/Mono KK1L: 6.71
D  6     Base+0    4     Output - DVK #4
D  7     Base+0    5     Output - Band bit 1 or DVK #5 KK1L: 6.71
D  8     Base+0    6     Output - Band bit 2 or DVK #6 KK1L: 6.71
D  9     Base+0    7     Output - Band bit 3 or WX0B SO2R Stereo/Mono KK1L: 6.71
S 10
S 11
S 12     Base+1    5     Input - Dit paddle
S 13     Base+1    4     Input - Dah paddle
C 14     Base+2    1     Input/Output - Used for paddle pullup or relay.
S 15     Base+1    3     Input - Foot switch input.
C 16     Base+2    2     Input/Output - Output PTT
C 17     Base+2    3     Input/Output - Output CW

  18-25                  Grounds

  None   Base+2    5     W9XT card record bit (set to 1, pulse memory, then
                         clear this bit to stop recording).

  BIT Patterns for Band bits:

  BAND   9   8   7   2      Value written to I/O port
  ----  --- --- --- ---     -------------------------
  160   lo  lo  lo  hi      $01   $00 is written if not one of these bands.
   80   lo  lo  hi  lo      $20
   40   lo  lo  hi  hi      $21
   30   lo  hi  lo  lo      $40
   20   lo  hi  lo  hi      $41
   17   lo  hi  hi  lo      $60
   15   lo  hi  hi  hi      $61
   12   hi  lo  lo  lo      $80
   10   hi  lo  lo  hi      $81
    6   hi  lo  hi  lo      $A0
    2   hi  lo  hi  hi      $A1
  222   hi  hi  lo  lo      $C0
  432   hi  hi  lo  hi      $C1
  902   hi  hi  hi  lo      $E0
  1296  hi  hi  hi  hi      $E1  }


TYPE
    k1eatimer = class
    public
       procedure timer(caughtup: boolean);
    end;

    SendStatusType = (NothingBeingSent, DitBeingSent, DahBeingSent);
    RotatorType = (NoRotator, DCU1Rotator, OrionRotator, RT21Rotator, YaesuRotator); {KK1L: 6.71 Added YaesuRotator}

    ShiftKeyType = (Shift, AltShift, None);

    InterfacedRadioType = (NoInterfacedRadio, K2,
                                              K3,
                                              K4,
                                              TS850,
                                              IC706,
                                              IC706II,
                                              IC706IIG,
                                              IC707,
                                              IC725,
                                              IC726,
                                              IC728,
                                              IC729,
                                              IC735,
                                              IC736,
                                              IC737,
                                              IC738,
                                              IC746,
                                              IC746PRO,
                                              IC756,
                                              IC756PRO,
                                              IC756PROII,
                                              IC761,
                                              IC765,
                                              IC775,
                                              IC781,
                                              RIGCTL
                                              );



VAR ActiveDVKPort:     parallelportx;
    DVKEnable:         boolean;
    DVKRadioEnable:    boolean;

    DVKRadio1StopCmd:  STR80;
    DVKRadio1DVK1Cmd:  STR80;
    DVKRadio1DVK2Cmd:  STR80;
    DVKRadio1DVK3Cmd:  STR80;
    DVKRadio1DVK4Cmd:  STR80;
    DVKRadio1DVK5Cmd:  STR80;
    DVKRadio1DVK6Cmd:  STR80;

    DVKRadio2StopCmd:  STR80;
    DVKRadio2DVK1Cmd:  STR80;
    DVKRadio2DVK2Cmd:  STR80;
    DVKRadio2DVK3Cmd:  STR80;
    DVKRadio2DVK4Cmd:  STR80;
    DVKRadio2DVK5Cmd:  STR80;
    DVKRadio2DVK6Cmd:  STR80;

    DVKControlKeyRecord: boolean;
    k1eatimerx:        k1eatimer;

    ActiveModemPort:   serialportx;
    ActiveMultiPort:   serialportx;
    ActiveRadio:       RadioType;
    InactiveRadio:     RadioType; {KK1L: 6.73}
    ActiveRotatorType: RotatorType;
    ActiveRotatorPort: serialportx;
    ActiveRTTYPort:    serialportx;
    ActiveStereoPort:  parallelportx; {KK1L: 6.71}


    BumpCount: INTEGER;
    BumpDelay: INTEGER;

    ReforkCount: INTEGER;
    ReforkDelay: INTEGER;

    ArdKeyer:          ArduinoKeyer;
    CPUKeyer:          K1EAKeyer;
    WinKey:            WinKeyer;
    YcccKey:           YcccKeyer;
    ActiveKeyer:       Keyer;
    so2rbox:           so2rinterface;
    scorerpt:          scorereport;

    CQRITEnabled:      BOOLEAN;

    DVKDelay: INTEGER;
    DVKPortAddress: WORD;
    DVPOn:          BOOLEAN;
    DVKClearAllBits, DVKClearMessageBits: BYTE; {KK1L: 6.72}

    EightBitRTTYPort:      BOOLEAN; {KK1L: 6.71}
    EnableSixDVKMessages:  BOOLEAN; {KK1L: 6.72}

    FootSwitchDebug:   BOOLEAN;
    FootSwitchMode:         FootSwitchModeType;
    PreviousFootSwitchMode: FootSwitchModeType;

    IcomCommandPause:    WORD;
    IcomRetries: INTEGER; {KK1L: 6.72}
    RadioOneIcomFilterByte:      BYTE;
    RadioTwoIcomFilterByte:      BYTE;
    RadioOneResponseTimeout: LONGINT;
    RadioTwoResponseTimeout: LONGINT;

    MultiPortBaudRate:      LONGINT;
    MultiReceiveCharBuffer: CharacterBuffer;
    MultiSendCharBuffer:    CharacterBuffer;
    MultiSendTimeStamp:     TimeRecord;          { Gets set whenever a message is sent }

    MultiUDPIP:   STRING;
    MultiUDPPort: LONGINT;

    MultiUDPReadSocket: LONGINT;
    MultiUDPWriteSocket: LONGINT;

    NAFileHeader: ARRAY [0..1023] OF BYTE;
    NAQSORecord: ARRAY [0..49] OF BYTE;

    NetDebug: BOOLEAN;
    NoPollDuringPTT: BOOLEAN;

    NetDebugBinaryOutput: FILE;
    NetDebugBinaryInput:  FILE;
    NetDebugTextOutput: TEXT;
    NetDebugTextInput:  TEXT;

    PacketReceiveCharBuffer: CharacterBuffer;
    PacketSendCharBuffer:    CharacterBuffer;

    PacketAddLF:             BOOLEAN;
    PollRadioOne:           BOOLEAN;
    PollRadioTwo:           BOOLEAN;

    Radio1BandOutputPort:     parallelportx;
    Radio1CommandDelay:       INTEGER;
    Radio1ControlDelay:       INTEGER;
    Radio1ControlPort:        serialportx;
    Radio1FrequencyAdder:     LONGINT;
    Radio1IcomFilterByte:     BYTE;
    Radio1Type:               InterfacedRadioType;

    Radio2BandOutputPort:     parallelportx;
    Radio2CommandDelay:       INTEGER;
    Radio2ControlDelay:       INTEGER;
    Radio2ControlPort:        serialportx;
    Radio2FrequencyAdder:     LONGINT;
    Radio2IcomFilterByte:     BYTE;
    Radio2Type:               InterfacedRadioType;

    RadioDebugWrite:          FILE;
    RadioDebugMode:           BOOLEAN;

    RelayControlPort:         keyerportx;
    RotatorSendCharBuffer:    CharacterBuffer;
    RotatorReceiveCharBuffer: CharacterBuffer;

    RTTYReceiveCharBuffer: CharacterBuffer;
    RTTYSendCharBuffer:    CharacterBuffer;

    StereoControlPin:         INTEGER; {KK1L: 6.71}
    SwapRadioRelaySense:      BOOLEAN;
    TalkDebugWrite:           FILE;
    TalkDebugMode:            BOOLEAN;
    TimerInitialized:         BOOLEAN;

    Tone: Beeper;
    Footsw: FootSwitchx;
    footparallel: FootSwitchx;

    footso2rArd: FootSwitchx;
    footso2ryccc: FootSwitchx;

    Radio1ReceiverAddress: BYTE;
    Radio2ReceiverAddress: BYTE;

    RITEnable:          BOOLEAN;

    RTTYPortAddress: WORD;
    RTTYReceiveString: Str20;
    RTTYSendString: Str20;

    ShiftKeyEnable:     ShiftKeyType;
    StableRadio1Freq:   LONGINT;
    StableRadio2Freq:   LONGINT;
    StereoPinState:     BOOLEAN; {KK1L: 6.71}

    Trace:              BOOLEAN;

    rig1,rig2 :radioctl;

    WeSentPing: BOOLEAN;

PROCEDURE ClearRIT;

PROCEDURE DVKEnableWrite;
PROCEDURE DVKDisableWrite;
FUNCTION  DVKMessagePlaying: BOOLEAN;

{KK1L: 6.71 Added Polling to keep from waiting for current FreqPoll}

FUNCTION  GetRadioParameters (Radio: RadioType;
                              RadioInfoString: STRING;
                              Var Freq: LONGINT;
                              Var Band: BandType;
                              Var Mode: ModeType;
                              Polling: BOOLEAN;
                              Debug: BOOLEAN): BOOLEAN;

PROCEDURE K1EAInit;

PROCEDURE K8CCBinFilePrint;

PROCEDURE DateStringToYearMonthDay (DateString: Str20; VAR Year, Month, Day: WORD);
FUNCTION  Norm2Unix (Year, Month, Day, Hour, Minute, Second: WORD): LONGINT;
PROCEDURE TimeStringToHourAndMinute (TimeString: Str20;  VAR Hour, Minute: WORD);
PROCEDURE Unix2Norm (Date: LongInt; VAR Year, Month, Day, Hour, Minute, Second: Word);

PROCEDURE OutputBandInfo (Radio: RadioType; Band: BandType);
PROCEDURE PutRadioIntoSplit (Radio: RadioType);
PROCEDURE PutRadioOutOfSplit (Radio: RadioType); {KK1L: 6.64 Added to recover from bandmap split}
PROCEDURE SendMultiMessage (Message: STRING);
PROCEDURE SendPacketMessage (Message: STRING);
PROCEDURE SendRotatorMessage (Message: STRING);
PROCEDURE SetDVKDelay (Delay: INTEGER);
PROCEDURE SetRadioFreq (Radio: RadioType; Freq: LONGINT; Mode: ModeType; VFO: Char);
PROCEDURE SetRelayForActiveRadio (Radio: RadioType);
PROCEDURE SetStereoPin (PinNumber: INTEGER; PinSet: BOOLEAN); {KK1L: 6.71}
PROCEDURE StartDVK (MemorySwitch: INTEGER);
PROCEDURE SwapVFOS;   { Swap VFOs on radio }

FUNCTION  TS850CompatableRadio (Radio: InterfacedRadioType): BOOLEAN;

PROCEDURE Wait (DelayTimeMs: LONGINT);
PROCEDURE TimerInit;
PROCEDURE CloseDebug;


IMPLEMENTATION

Uses LogWind {KK1L: 6.71 added for DEBUG (to use QuickDisplay)}
   ,unix,baseunix,sysutils,linuxsound,timer,keycode,xkb;

CONST ParallelOutputPullupOffset  = 5;
      ParallelOutputAddressOffset = 2;
      ParallelInputAddressOffset  = 1;



VAR


    DelayCount:   LONGINT;
    DoingDVK:     BOOLEAN;
    DoingModem:   BOOLEAN;
    DoingMulti:   BOOLEAN;
    DoingPacket:  BOOLEAN;
    DoingRotator: BOOLEAN;
    DoingRTTY:    BOOLEAN;
    DVKTimeOut:   INTEGER;

    LastRadioOneFreq: LONGINT;
    LastRadioTwoFreq: LONGINT;

    ModemCharacterSentDelayCount: INTEGER;
    ModemDelayCount:              INTEGER;

    MultiCharacterSentDelayCount: INTEGER;
    MultiDelayCount:              INTEGER;

    PacketOutputDelay:        INTEGER;

    RadioOneBandOutputStatus: BandType;
    RadioTwoBandOutputStatus: BandType;


    RTTYCharacterSentDelayCount: INTEGER;
    RTTYDelayCount:              INTEGER;

FUNCTION IsLeapYear (Year: Word): BOOLEAN;

    BEGIN
    IF Year MOD 100 = 0 THEN
        BEGIN
        IF (Year MOD 400 = 0) THEN
            IsLeapYear := True
        ELSE
            IsLeapYear := False;

        Exit;
        END;

    IsLeapYear := Year MOD 4 = 0;
    END;



FUNCTION Norm2Unix (Year, Month, Day, Hour, Minute, Second: WORD): LONGINT;

VAR UnixDate: LONGINT;
    Index: WORD;

    BEGIN
    UnixDate := 0; {initialize}

    Inc (UnixDate, Second);                 { add seconds}
    Inc (UnixDate, SecsPerMinute * Minute); { add minutes}
    Inc (UnixDate, SecsPerHour   * Hour);   { add hours}

    { add days }

    Inc (UnixDate, (SecsPerDay * (Day - 1)));

    { We now have how many seconds have passed so far in the month }

    { Figure out how many hours have passed in this year up to the end
      of the previous day }

    IF IsLeapYear (Year) THEN
        DaysPerMonth [02] := 29
    ELSE
        DaysPerMonth [02] := 28; {Check for Feb. 29th}

    { Add in seconds for completed months so far }

    Index := 1;

    IF Month > 1 THEN
        FOR Index := 1 TO Month - 1 DO  {has one month already passed?}
            Inc (UnixDate, (DaysPerMonth [Index] * SecsPerDay));

    { Now do the complete years }

    WHILE Year > 1970 DO
        BEGIN
        IF IsLeapYear (Year - 1) THEN
            Inc (UnixDate, SecsPerLeapYear)
        ELSE
            Inc (UnixDate, SecsPerYear);

       Dec (Year, 1);
       END;

    Norm2Unix := UnixDate;
    END;



PROCEDURE Unix2Norm (Date: LongInt; VAR Year, Month, Day, Hour, Minute, Second: Word);

VAR Done : Boolean;
    X : ShortInt;
    TotDays : Integer;

    BEGIN
    Year   := 1970;
    Month  := 1;
    Day    := 1;
    Hour   := 0;
    Minute := 0;
    Second := 0;

    { Count out the years }

    Done := False;

    WHILE NOT Done DO
      BEGIN
      IF IsLeapYear (Year) THEN
          BEGIN
          IF Date >= SecsPerLeapYear THEN
              BEGIN
              Inc (Year);
              Dec (Date, SecsPerLeapYear);
              END;
          END
      ELSE  { not a leap year }
          BEGIN
          IF Date >= SecsPerYear THEN
              BEGIN
              Inc (Year);
              Dec (Date, SecsPerYear);
              END;
          END;

      { See if we are done yet }

      IF IsLeapYear (Year) THEN
          BEGIN
          IF Date < SecsPerLeapYear THEN
              Done := True;
          END
      ELSE
          IF Date < SecsPerYear THEN
              Done := True;
      END;

    { Okay - we have the right year, and Date has just the remaining
      amount of seconds left in it }

    Done := False;

    TotDays := Date Div SecsPerDay;   { Number of Days we need to count out }

    IF TotDays > 0 THEN
        BEGIN
        IF IsLeapYear (Year) THEN
            BEGIN
            DaysPerMonth [2] := 29;

            X := 1;

            REPEAT
                IF (TotDays <= DaysPerLeapYear [x]) Then
                    BEGIN
                    Month := X;
                    Done := True;
                    Dec(Date, (TotDays * SecsPerDay));
                    Day := DaysPerMonth [Month] - (DaysPerLeapYear [Month] - TotDays) + 1;
                    END
                ELSE
                    Done := False;

                Inc(X);

            UNTIL Done OR (X > 12);
            END

        ELSE { Not a leap year }
            BEGIN
            DaysPerMonth[02] := 28;

            X := 1;

            REPEAT
                IF (TotDays <= DaysPerYear[x]) THEN
                    BEGIN
                    Month := X;
                    Done := True;
                    Dec (Date, (TotDays * SecsPerDay));
                    Day := DaysPerMonth [Month] - (DaysPerYear [Month] - TotDays) + 1;
                    END
                ELSE
                    Done := False;

            Inc(X);
            UNTIL Done OR (X > 12);
            END;
        END;

    { Now we have the month and day - we just need to do the easy stuff }

    Hour := Date DIV SecsPerHour;

    Dec (Date, (Hour * SecsPerHour));

    Minute := Date DIV SecsPerMinute;
    Dec (Date, (Minute * SecsPerMinute));
    Second := Date;
    END;



PROCEDURE DateStringToYearMonthDay (DateString: Str20; VAR Year, Month, Day: WORD);

VAR xResult: INTEGER;
    YearString, DayString: Str20;

    BEGIN
    DateString := UpperCase (DateString);

    YearString := Copy (DateString, Length (DateString) - 1, 2);

    { If I live to be 130, this might be a problem... }

    IF YearString >= '70' THEN
        BEGIN
        Val (YearString, Year, xResult);
        Year := Year + 1900;
        END
    ELSE
        BEGIN
        Val (YearString, Year, xResult);
        Year := Year + 2000;
        END;
    if xResult <> 0 then Year := 1900; //shouldn't happen

    IF StringHas (DateString, 'JAN') THEN Month := 1 ELSE
     IF StringHas (DateString, 'FEB') THEN Month := 2 ELSE
      IF StringHas (DateString, 'MAR') THEN Month := 3 ELSE
       IF StringHas (DateString, 'APR') THEN Month := 4 ELSE
        IF StringHas (DateString, 'MAY') THEN Month := 5 ELSE
         IF StringHas (DateString, 'JUN') THEN Month := 6 ELSE
          IF StringHas (DateString, 'JUL') THEN Month := 7 ELSE
           IF StringHas (DateString, 'AUG') THEN Month := 8 ELSE
            IF StringHas (DateString, 'SEP') THEN Month := 9 ELSE
             IF StringHas (DateString, 'OCT') THEN Month := 10 ELSE
              IF StringHas (DateString, 'NOV') THEN Month := 11 ELSE
               IF StringHas (DateString, 'DEC') THEN Month := 12 ELSE
                   Month := 0;

    DayString := Copy (DateString, 1, 2);
    Val (DayString, Day, xResult);
    END;



PROCEDURE TimeStringToHourAndMinute (TimeString: Str20;  VAR Hour, Minute: WORD);

{ Works for either hh:mm or hhmm }

VAR TempString: Str20;

    BEGIN
    TempString := Copy (TimeString, 1, 2);

    Val (TempString, Hour);

    TempString := Copy (TimeString, Length (TimeString) - 1, 2);

    Val (TempString, Minute);
    END;







FUNCTION TS850CompatableRadio (Radio: InterfacedRadioType): BOOLEAN;

{ Used to see if some function that the TS850 supports (and radios that
  support the TS850 instructions) like RIT. }

    BEGIN
    TS850CompatableRadio := (Radio = TS850) OR (Radio = K2) OR (Radio = K3) OR (Radio = K4);
    END;


PROCEDURE AddK1EACheckSumToString (VAR Message: STRING);

VAR Index, Total: BYTE;

    BEGIN
    Total := 0;

    IF Length (Message) > 0 THEN
        FOR Index := 1 TO Length (Message) DO
            Total := Total + Ord (Message [Index]);

    Total := Total OR $80;

    Message := Message + Chr (Total);
    END;


PROCEDURE PutRadioIntoSplit (Radio: RadioType);
BEGIN
    CASE Radio OF

        RadioOne: rig1.putradiointosplit;
        RadioTwo: rig2.putradiointosplit;
    END;
END;


PROCEDURE PutRadioOutOfSplit (Radio: RadioType);
BEGIN
    CASE Radio OF

        RadioOne: rig1.putradiooutofsplit;
        RadioTwo: rig2.putradiooutofsplit;
    END;
END;

PROCEDURE OutputBandInfo (Radio: RadioType; Band: BandType);

VAR Image: BYTE;
    data: integer;
{KK1L: Note I can create personized freq range output by calling BandOutputFreqLimits proc (to be created)}
{           Using frequency should be okay, since if no radio connected then can use TR band data}

    BEGIN
    CASE Band OF
        Band160:
        begin
           Image := $01;
           data := 1;
        end;
        Band80:
        begin
           Image := $20;
           data := 2;
        end;
        Band40:
        begin
           Image := $21;
           data := 3;
        end;
        Band30:
        begin
           Image := $40;
           data := 4;
        end;
        Band20:
        begin
           Image := $41;
           data := 5;
        end;
        Band17:
        begin
           Image := $60;
           data := 6;
        end;
        Band15:
        begin
           Image := $61;
           data := 7;
        end;
        Band12:
        begin
           Image := $80;
           data := 8;
        end;
        Band10:
        begin
           Image := $81;
           data := 9;
        end;
        Band6:
        begin
           Image := $A0;
           data := 10;
        end;
        Band2:
        begin
           Image := $A1;
           data := 11;
        end;
        Band222:
        begin
           Image := $C0;
           data := 12;
        end;
        Band432:
        begin
           Image := $C1;
           data := 13;
        end;
        Band902:
        begin
           Image := $E0;
           data := 14;
        end;
        Band1296:
        begin
           Image := $E1;
           data := 15;
        end;
        ELSE      Image := $00;
        END;

    IF Radio = RadioOne THEN
        BEGIN
        IF Band = RadioOneBandOutputStatus THEN Exit;
        RadioOneBandOutputStatus := Band;

        so2rbox.setrig1band(data);
        IF Radio1BandOutputPort <> nil THEN
            Radio1BandOutputPort.writedata($e1,Image);
        END

    ELSE
        BEGIN
        IF Band = RadioTwoBandOutputStatus THEN Exit;
        RadioTwoBandOutputStatus := Band;

        so2rbox.setrig2band(data);
        IF Radio2BandOutputPort <> nil THEN
           Radio2BandOutputPort.writedata($e1,Image);
        END;
    END;




PROCEDURE StartDVK (MemorySwitch: INTEGER);

VAR Image: BYTE;

    BEGIN
    IF NOT DVPOn THEN Exit;
    IF DVKRadioEnable then
    begin
       CASE MemorySwitch OF
        0: begin
           if activeradio = radioone then
              rig1.directcommand(DVKRadio1StopCmd);
           if activeradio = radiotwo then
              rig2.directcommand(DVKRadio2StopCmd);
           end;

        1: begin
           if activeradio = radioone then
              rig1.directcommand(DVKRadio1DVK1Cmd);
           if activeradio = radiotwo then
              rig2.directcommand(DVKRadio2DVK1Cmd);
           end;

        2: begin
           if activeradio = radioone then
              rig1.directcommand(DVKRadio1DVK2Cmd);
           if activeradio = radiotwo then
              rig2.directcommand(DVKRadio2DVK2Cmd);
           end;

        3: begin
           if activeradio = radioone then
              rig1.directcommand(DVKRadio1DVK3Cmd);
           if activeradio = radiotwo then
              rig2.directcommand(DVKRadio2DVK3Cmd);
           end;

        4: begin
           if activeradio = radioone then
              rig1.directcommand(DVKRadio1DVK4Cmd);
           if activeradio = radiotwo then
              rig2.directcommand(DVKRadio2DVK4Cmd);
           end;

        5: begin
           if activeradio = radioone then
              rig1.directcommand(DVKRadio1DVK5Cmd);
           if activeradio = radiotwo then
              rig2.directcommand(DVKRadio2DVK5Cmd);
           end;

        6: begin
           if activeradio = radioone then
              rig1.directcommand(DVKRadio1DVK6Cmd);
           if activeradio = radiotwo then
              rig2.directcommand(DVKRadio2DVK6Cmd);
           end;
        END;
        exit;
    end;

    CASE MemorySwitch OF
        0: BEGIN
           IF (Radio1BandOutputPort <> ActiveDVKPort) AND
              (Radio2BandOutputPort <> ActiveDVKPort) THEN
              BEGIN
                  Image :=  $1;     { Abort message }
                  DVKDelay := 0;
              END
              ELSE
                  Exit;
           END;

        1: Image :=  $2;      { Memory one   }
        2: Image :=  $4;      { Memory two   }
        3: Image :=  $8;      { Memory three }
        4: Image := $10;      { Memory four  }
        {5: IF EnableSixDVKMessages THEN Image := $20 ELSE Exit;} {KK1L: 6.71}{KK1L: 6.72 added IF}{KK1L: 6.73}
        {6: IF EnableSixDVKMessages THEN Image := $40 ELSE Exit;} {KK1L: 6.71}{KK1L: 6.72 added IF}{KK1L: 6.73}
        5: Image := $20;  { Memory five  } {KK1L: 6.73}
        6: Image := $40;  { Memory six   } {KK1L: 6.73}
        ELSE Exit;
        END;

    if ActiveDVKPort <> nil then
    begin
       if ActiveDVKPort.devname = 'yccc' then
       begin
          yccckey.setaux(3,image and $0f);
          yccckey.setaux(4,(image and $f0) shr 4);
       end
       else
          ActiveDVKPORT.writedata($7f,Image);
    end;

    DVKTimeOut := 40;
    END;



{KK1L: 6.71 Started coding for the stereo pin stuff}

PROCEDURE SetStereoPin (PinNumber: INTEGER; PinSet: BOOLEAN);

VAR Image: BYTE;

    BEGIN
    if ActiveStereoPort = nil then exit;

    CASE PinNumber OF
        5: Image :=  $08;      { Pin five, bit 3 }
        9: Image :=  $80;      { Pin nine, bit 7 }
        ELSE Exit;
        END;

    if ActiveStereoPort = nil then exit;
    If PinSet then
       ActiveStereoPort.writedata(Image,Image)
    else
       ActiveStereoPort.writedata(Image,$00);

    END;

PROCEDURE DVKEnableWrite;

{ This procedure will turn on the fifth bit of the third LPT port which
  will set the DVK up to be written into. }

    BEGIN
    if ActiveDVKPort <>  nil then
       if ActiveDVKPort.devname <> 'yccc' then
          ActiveDVKPort.writedata($20,$20);
    END;


PROCEDURE DVKDisableWrite;

{ This procedure will stop the recording process on the DVK. }

    BEGIN
    if ActiveDVKPort <> nil  then
       if ActiveDVKPort.devname <> 'yccc' then
          ActiveDVKPort.writedata($20,$00);
    END;


PROCEDURE SetRelayForActiveRadio (Radio: RadioType);

    BEGIN
    if RelayControlPort = nil then exit;

    IF SwapRadioRelaySense THEN
        IF Radio = RadioOne THEN
            Radio := RadioTwo
        ELSE
            Radio := RadioOne;

    CASE Radio OF
        RadioOne:
           RelayControlPort.relayhigh(true);

        RadioTwo:
           RelayControlPort.relayhigh(false);
        END;

    Wait (2);
    END;


PROCEDURE SendMultiMessage (Message: STRING);

{ Works for both N6TR and new in 2024 - UDP mode }

VAR CharPointer: INTEGER;

    BEGIN
    IF Message = '' THEN Exit;

    MarkTime (MultiSendTimeStamp);

    { If sending messages via UDP - just send it - don't bother with slip format or serial buffer }

    IF MultiUDPPort > 0 THEN
        BEGIN
        FPSend (MultiUDPWriteSocket, @Message [1], Length (Message), 0);
        Exit;
        END;

    { Now using old method using serial buffer and slip format }

    Message := SlipMessage (Message);    { We use slip format for N6TR messages }

    { If we don't have enough room for the message, we will have to
      wait until we do as we have no other choice.  }

    IF NetDebug THEN
        BEGIN
        IF MultiSendCharBuffer.FreeSpace < Length (Message) THEN
            SendMorse ('PBF PBF');

        SaveAndSetActiveWindow (BandMapWindow);
        GoToXY (1, 22);
        ClrEol;
        END;

    { This is obviously very old - but not an issue for UDP stuff }

    WHILE NOT MultiSendCharBuffer.FreeSpace >= Length (Message) DO;

    { I guess we will still use the buffer to send UDP messages - I will just have
      to suck all of the data out when sending the message }

    FOR CharPointer := 1 TO Length (Message) DO
        BEGIN
        MultiSendCharBuffer.AddEntry (Ord (Message [CharPointer]));

        IF NetDebug THEN
            BEGIN
            BlockWrite (NetDebugBinaryOutput, Message [CharPointer], 1);

            IF (Message [CharPointer] >= ' ') AND
               (Message [CharPointer] <= 'z') THEN
                   Write (Message [CharPointer]);
            END;
        END;

    IF NetDebug THEN RestorePreviousWindow;
    END;


PROCEDURE SendPacketMessage (Message: STRING);

VAR CharPointer: INTEGER;

    BEGIN
    IF Length (Message) > 0 THEN
        BEGIN

        { This is ugly!! }

        WHILE NOT PacketSendCharBuffer.FreeSpace >= Length (Message) DO;

        FOR CharPointer := 1 TO Length (Message) DO
            PacketSendCharBuffer.AddEntry (Ord (Message [CharPointer]));
        END;
    END;



PROCEDURE SendRotatorMessage (Message: STRING);

VAR CharPointer: INTEGER;

    BEGIN
    IF Length (Message) > 0 THEN
        BEGIN

        { This is ugly!! }

        WHILE NOT RotatorSendCharBuffer.FreeSpace >= Length (Message) DO;

        FOR CharPointer := 1 TO Length (Message) DO
            RotatorSendCharBuffer.AddEntry (Ord (Message [CharPointer]));
        END;
    END;


PROCEDURE SetRadioFreq (Radio: RadioType; Freq: LONGINT; Mode: ModeType; VFO: Char);

 { Freq is in hertz - without frequency adder removed yet. }

    BEGIN
    CASE Radio OF

        RadioOne: BEGIN
                  Freq := Freq - Radio1FrequencyAdder;
                  StableRadio1Freq := Freq;
                  LastRadioOneFreq := Freq;
                  rig1.setradiofreq(freq,mode,vfo);
                  END;

        RadioTwo: BEGIN
                  Freq := Freq - Radio2FrequencyAdder;
                  StableRadio2Freq := Freq;
                  LastRadioTwoFreq := Freq;
                  rig2.setradiofreq(freq,mode,vfo);
                  END;
        END;
    END;

PROCEDURE SwapVFOs;

    BEGIN
    IF ActiveRadio = RadioOne THEN
        rig1.swapvfo
    else
        rig2.swapvfo;
    END;


PROCEDURE ClearRIT;

    BEGIN
    IF ActiveRadio = RadioOne THEN
        rig1.clearrit
    ELSE
        rig2.clearrit;
    END;


PROCEDURE BumpRITUp;

    BEGIN
    IF ActiveRadio = RadioOne THEN
        rig1.bumpritup
    ELSE
        rig2.bumpritup;
    END;



PROCEDURE BumpRITDown;

    BEGIN
    IF ActiveRadio = RadioOne THEN
        rig1.bumpritdown
    ELSE
        rig2.bumpritdown;
    END;

PROCEDURE BumpVFOUp;

    BEGIN
    IF ActiveRadio = RadioOne THEN
        rig1.bumpvfoup
    ELSE
        rig2.bumpvfoup;
    END;



PROCEDURE BumpVFODown;

    BEGIN
    IF ActiveRadio = RadioOne THEN
        rig1.bumpvfodown
    ELSE
        rig2.bumpvfodown;
    END;


VAR FreqLogLast1, FreqLogLast2: LONGINT;

PROCEDURE LogRadioFrequency (Radio: RadioType; Freq: LONGINT);

{ N6TR 2026-12: append "HH:MM:SS R1 1823410" to FREQLOG.TXT whenever a radio's
  frequency changes, so contest audio clips can be cut from when the radio moved. }

VAR FileWrite: TEXT;
    RadioName: STRING;

    BEGIN
    IF Radio = RadioOne THEN
        BEGIN
        IF Freq = FreqLogLast1 THEN Exit;
        FreqLogLast1 := Freq;
        RadioName := 'R1';
        END
    ELSE
        BEGIN
        IF Freq = FreqLogLast2 THEN Exit;
        FreqLogLast2 := Freq;
        RadioName := 'R2';
        END;

    OpenFileForAppend (FileWrite, 'FREQLOG.TXT');
    WriteLn (FileWrite, GetFullTimeString, ' ', RadioName, ' ', Freq);
    Close (FileWrite);
    END;



FUNCTION GetRadioParameters (Radio: RadioType;
                             RadioInfoString: STRING;
                             Var Freq: LONGINT;
                             Var Band: BandType;
                             Var Mode: ModeType;
                             Polling: BOOLEAN;
                             Debug: BOOLEAN): BOOLEAN;


    BEGIN
    IF Radio = RadioOne THEN
        BEGIN
        rig1.getradioparameters (freq, band, mode);

        IF (Abs (LastRadioOneFreq - Freq) > 200000) AND (StableRadio1Freq <> 0) THEN
            BEGIN
            LastRadioOneFreq := Freq;
            Freq := StableRadio1Freq;
            END
        ELSE
            BEGIN
            LastRadioOneFreq := Freq;
            StableRadio1Freq := Freq;
            END;
        Freq := Freq + Radio1FrequencyAdder;
        END

    ELSE  { RadioTwo }
        BEGIN
        rig2.getradioparameters(freq,band,mode);

        IF (Abs (LastRadioTwoFreq - Freq) > 200000) AND (StableRadio2Freq <> 0) THEN
            BEGIN
            LastRadioTwoFreq := Freq;
            Freq := StableRadio2Freq;
            END
        ELSE
            BEGIN
            LastRadioTwoFreq := Freq;
            StableRadio2Freq := Freq;
            END;

        Freq := Freq + Radio2FrequencyAdder;
        END;

    LogRadioFrequency (Radio, Freq);
    GetRadioParameters := True;
    END;

FUNCTION DVKMessagePlaying: BOOLEAN;

    BEGIN
    DVKMessagePlaying := DVKDelay > 0;
    END;


PROCEDURE SetDVKDelay (Delay: INTEGER);

    BEGIN
    DVKDelay := Round (Delay / 1.68);
    END;


procedure k1eatimer.timer (caughtup: boolean);

{ Welcome to the heart beat of the TR Logging Program.  This interrupt
  will occur every 1.68 milliseconds (every 3.36 milliseconds if running
  in TR SLOW mode).

  The following things happen during this interrupt:

      - Decrement delay count for Wait Routine (if > 0).
      - Check beeper count and state.
      - Check Paddle port inputs.
      - Check Packet port (input and output buffers).
      - Check CW Demod port (input only);
      - Multi port (input and output buffers).
      - DVK pulse time out.
      - Tuning keys (left control and left shift).
      - RIT keys (left and right shift keys).
      - PTT timeout and CW Status.

  This procedure also performs the jump to the old interrupt 08 handler
  when appropriate to keep the system clock ticking correctly.  (ie: every
  32 times (or 16 if TR SLOW)) }


//INTERRUPT;

VAR TempChar:   CHAR;
    TempByte:   BYTE;
    tempint: integer;

    BEGIN
    caughtup := true;   { this seems to make passing the parameter useless }

    { Check multi input port real quick - we check it again later. }

    IF caughtup THEN
        WHILE DoingMulti AND ActiveMultiPort.CharReady DO
            BEGIN
            TempByte := Ord (ActiveMultiPort.ReadChar);
            MultiReceiveCharBuffer.AddEntry (TempByte);
            END;

    { Decrement or increment various counts or timers }

    IF DelayCount > 0  THEN Dec (DelayCount);
    IF BumpCount > 0   THEN Dec (BumpCount);
    IF ReforkCount > 0 THEN Dec (ReforkCount);
    IF DVKDelay   > 0  THEN Dec (DVKDelay);

    { I have a problem doing this with the Arduino Keyer since it is the
      sole authority on how long the CW has been stopped }

    IF ActiveKeyer <> ArdKeyer THEN
        BEGIN
        tempint := ActiveKeyer.GetCountsSinceLastCW;
        IF tempint <> 0 THEN ActiveKeyer.SetCountsSinceLastCW (tempint + 1);
        END;

    { I am not sure I like sending this every millisecond? I am not even sure
      this ever gets called in the case of the Arduino or YCCC keyer }

   IF FootSwitchMode <> PreviousFootSwitchMode THEN
       BEGIN
       CASE FootSwitchMode OF
           Normal:  ActiveKeyer.LetFootSwitchControlPTT;  { This does nothing for YCCC }

           CWGrant: ArdKeyer.SetCWGrant (True);

           TBSIQSSB: ArdKeyer.FootSwitch2BSIQSSB;

           ELSE
               ArdKeyer.ClearFootSwitchControlPTT;
           END;

       PreviousFootSwitchMode := FootSwitchMode;
       END;

    { Check the Beep count and status. }

    if caughtup then Tone.Timer;

    { First we check the keyer status }

    if caughtup then ActiveKeyer.Timer;

    if caughtup then Footsw.timer;

    { Next we check the Packet Port }

    IF caughtup THEN
        IF DoingPacket THEN
            BEGIN
            WHILE ActivePacketPort.CharReady DO
                BEGIN
                TempChar := ActivePacketPort.ReadChar;
                // PacketReceiveCharBuffer.AddEntry (Ord (TempChar) AND $7F);
                // Try to get xterm packet port to work better
                PacketReceiveCharBuffer.AddEntry (Ord (TempChar));
                IF (TempChar = CarriageReturn) AND PacketAddLF THEN
                    PacketReceiveCharBuffer.AddEntry (Ord (LineFeed));
                END;

            IF PacketOutputDelay = 0 THEN
                BEGIN
                IF PacketSendCharBuffer.GetNextByte (TempByte) THEN
                    BEGIN
                    PacketSendChar (ActivePacketPort, Chr (TempByte));
                    PacketOutputDelay := 5;
                    END;
                END
            ELSE
               Dec (PacketOutputDelay);
            END;

    { Check the rotator control port }

    IF caughtup THEN
        IF DoingRotator THEN
            BEGIN
            IF RotatorSendCharBuffer.GetNextByte (TempByte) THEN
                SendChar (ActiveRotatorPort, Chr (TempByte));

            WHILE ActiveRotatorPort.CharReady DO
                BEGIN
                TempChar := ActiveRotatorPort.ReadChar;
                RotatorReceiveCharBuffer.AddEntry (Ord (TempChar));
                END;
            END;

    { Now we check the RTTY port }

    IF DoingRTTY THEN
        BEGIN
        IF RTTYCharacterSentDelayCount = 0 THEN
            BEGIN
            IF RTTYSendCharBuffer.GetNextByte (TempByte) THEN
                SendChar (ActiveRTTYPort, Chr(TempByte));

            RTTYCharacterSentDelayCount := RTTYDelayCount;
            END
        ELSE
            Dec (RTTYCharacterSentDelayCount);

        IF ActiveRTTYPort.CharReady THEN
            BEGIN
            TempByte := Ord(ActiveRTTYPort.ReadChar);
            RTTYReceiveCharBuffer.AddEntry (TempByte);
            END;
        END;

    { Now we check the multi port and modem ports }

    IF caughtup THEN
        IF DoingMulti AND NOT DoingModem THEN  { Old routine - not touched }
            BEGIN
            IF MultiCharacterSentDelayCount = 0 THEN
                BEGIN
                WHILE MultiSendCharBuffer.GetNextByte (TempByte) DO
                    ActiveMultiPort.putchar(Char(TempByte));

                MultiCharacterSentDelayCount := MultiDelayCount;
                END
            ELSE
                Dec (MultiCharacterSentDelayCount);

            WHILE ActiveMultiPort.CharReady DO
                BEGIN
                TempByte := Ord(ActiveMultiPort.ReadChar);
                MultiReceiveCharBuffer.AddEntry (TempByte);
                END;
            END
        ELSE
            IF DoingMulti AND DoingModem THEN  { Doing both }
                BEGIN

                { Characters coming in on multi port get put into buffer }

                WHILE ActiveMultiPort.CharReady DO
                    BEGIN
                    TempByte := Ord(ActiveMultiPort.readchar);
                    MultiReceiveCharBuffer.AddEntry (TempByte);
                    END;

                { Characters that are in the send character buffer get sent
                  to the MODEM }

                IF MultiCharacterSentDelayCount = 0 THEN
                    BEGIN
                    IF MultiSendCharBuffer.GetNextByte (TempByte) THEN
                        ActiveModemPort.putchar(Char(TempByte));

                    MultiCharacterSentDelayCount := MultiDelayCount;
                    END
                ELSE
                    Dec (MultiCharacterSentDelayCount);

                { Characters from MODEM get sent out to the network - no buffer }

                IF ActiveModemPort.CharReady THEN
                    BEGIN
                    TempByte := Ord(ActiveModemPort.ReadChar);
                    ActiveModemPort.PutChar(Char(TempByte));
                    END;

                END
            ELSE
                IF DoingModem THEN  { Not doing Multi }
                    BEGIN

                    { Characters from modem port get put into multi RX buffer }

                    IF ActiveModemPort.CharReady THEN
                        BEGIN
                        TempByte := Ord(ActiveModemPort.ReadChar);
                        MultiReceiveCharBuffer.AddEntry (TempByte);
                        END;

                    { Characters that are in the multi send character buffer get
                      sent to the MODEM }

                    IF ModemCharacterSentDelayCount = 0 THEN
                        BEGIN
                        IF MultiSendCharBuffer.GetNextByte (TempByte) THEN
                            ActiveModemPort.PutChar(Char(TempByte));

                        ModemCharacterSentDelayCount := ModemDelayCount;
                        END
                    ELSE
                        Dec (ModemCharacterSentDelayCount);

                    END;

    { Now we check for DVK timeout }

    IF caughtup THEN
        IF DoingDVK AND (DVKTimeout > 0) THEN
            BEGIN
            Dec (DVKTimeOut);

            IF (DVKTimeOut = 0) and (ActiveDVKPort <> nil) THEN
                IF (ActiveDVKPort.devname = 'yccc') THEN
                    BEGIN
                    yccckey.setaux(3,0);
                    yccckey.setaux(4,0);
                    END
                ELSE
                    IF (Radio1BandOutputPort <> ActiveDVKPort) AND
                       (Radio2BandOutputPort <> ActiveDVKPort) THEN
                        ActiveDVKPort.writedata($7f,$00)
                   ELSE
                        ActiveDVKPort.writedata($7e,$00);
            END;

    IF caughtup THEN
        IF ReforkCount = 0 THEN
            BEGIN
            ReforkCount := ReforkDelay;
            IF (ActivePacketPort <> Nil) THEN ActivePacketPort.refork;
            IF (ActiveMultiPort <> Nil) THEN ActiveMultiPort.refork;
            IF radio1type = RIGCTL THEN radio1controlport.refork;
            IF radio2type = RIGCTL THEN radio2controlport.refork;
            IF scorerpt.enabled THEN scorerpt.refork;
            END;

    IF RitEnable AND (ShiftKeyEnable <> None) AND (BumpCount = 0) THEN
        BEGIN
        IF CQRITEnabled THEN
            BEGIN
            CASE ritshift OF
                1: BEGIN
                   BumpRITUp;
                   BumpCount := BumpDelay;
                   END;
                2: BEGIN
                   BumpRITDown;
                   BumpCount := BumpDelay;
                   END;
                3: BEGIN
                   ClearRIT;
                   BumpCount := BumpDelay;
                   END;
                END;
            END
        ELSE
            CASE ritshift OF
                1: BEGIN
                   BumpVFOUp;
                   BumpCount := BumpDelay;
                   END;
                2: BEGIN
                   BumpVFODown;
                   BumpCount := BumpDelay;
                   END;
                END;
        END;
    END;



PROCEDURE TimerInit;

    BEGIN
    DoingDVK := ActiveDVKPort <> nil;

    IF ActiveMultiPort <> nil THEN
        BEGIN
        DoingMulti := True;
        MultiReceiveCharBuffer.InitializeBuffer;
        MultiSendCharBuffer.InitializeBuffer;

        IF NetDebug THEN
            BEGIN
            Assign  (NetDebugBinaryOutput, 'NETOUT.BIN');
            Rewrite (NetDebugBinaryOutput, 1);
            Assign  (NetDebugBinaryInput,  'NETIN.BIN');
            Rewrite (NetDebugBinaryInput, 1);
            END;
        END;

    IF ActiveModemPort <> nil THEN
        DoingModem := True;

    IF ActivePacketPort <> nil THEN
        BEGIN
        DoingPacket := True;
        PacketReceiveCharBuffer.InitializeBuffer;
        PacketSendCharBuffer.InitializeBuffer;
        END;

    IF ActiveRotatorPort <> nil THEN
        BEGIN
        DoingRotator := True;
        RotatorReceiveCharBuffer.InitializeBuffer;
        RotatorSendCharBuffer.InitializeBuffer;
        END;

    IF ActiveRTTYPort <> nil THEN
        BEGIN
        DoingRTTY := True;

        RTTYReceiveCharBuffer.InitializeBuffer;
        RTTYSendCharBuffer.InitializeBuffer;
        END;


//    IF RadioDebugMode THEN
//        BEGIN
//        Assign  (RadioDebugWrite, 'RADIO.DBG');
//        ReWrite (RadioDebugWrite, 1);
//        END;

    IF TalkDebugMode THEN
        BEGIN
        Assign  (TalkDebugWrite, 'TALK.DBG');
        ReWrite (TalkDebugWrite, 1);
        END;

    IF (Not Tone.isBeeping) THEN LNoSound;
    IF NOT TimerInitialized THEN
        BEGIN
        timerinitialize;
        BumpCount := 0;
        ModemDelayCount := 0;
        MultiDelayCount := 0;
        RTTYDelayCount  := 0;
        BumpDelay := 50;
        TimerInitialized := true;

        END;
    END;

PROCEDURE K1EAInit;

{ Is run at the end of this unit during startup }

    BEGIN
    ArdKeyer := ArduinoKeyer.create;
    CPUKeyer := K1EAKeyer.create;
    WinKey := WinKeyer.create;
    YcccKey := YcccKeyer.create;

    so2rbox := so2rinterface(YcccKey);
    scorerpt := scorereport.create;

    Footparallel := FootSwitchx.create;
    Footso2rArd  := FootSwitchArdx.create (so2rbox);
    Footso2ryccc := FootSwitchYcccx.create(so2rbox);

    Footsw := Footparallel;
    Tone := Beeper.create;

    CPUKeyer.SetBeeper(Tone);
    CPUKeyer.SetFootSwitch(Footsw);
    WinKey.SetFootSwitch(Footsw);

    { Default unless config commands change it }

    ActiveKeyer := CPUKeyer;

    RITEnable         := True;
    CQRITEnabled      := True;

    ActiveMultiPort   := nil;
    ActivePacketPort  := nil;
    ActiveRotatorPort := nil;
    ActiveRTTYPort    := nil;
    ActiveStereoPort  := nil; {KK1L: 6.72 Forgot this from 6.71}

    DelayCount  := 0;

    DoingModem  := False;
    DoingMulti  := False;
    DoingRTTY   := False;

    DVKTimeOut  := 0;

    ModemCharacterSentDelayCount := 0;
    MultiCharacterSentDelayCount := 0;

    MultiReceiveCharBuffer.GoAway;
    MultiSendCharBuffer.GoAway;

    PacketReceiveCharBuffer.GoAway;
    PacketSendCharBuffer.GoAway;

    PacketOutputDelay       := 0;

    Radio1BandOutputPort := nil;
    Radio2BandOutputPort := nil;

    Radio1ControlDelay       := 0;
    Radio2ControlDelay       := 0;
    Radio1ControlPort        := nil;
    Radio2ControlPort        := nil;

    RadioDebugMode           := False;

    RotatorSendCharBuffer.GoAway;

    RTTYReceiveCharBuffer.GoAway;
    RTTYSendCharBuffer.GoAway;

    RTTYCharacterSentDelayCount := 0;

    TalkDebugMode            := False;
    END;

PROCEDURE CloseDebug;
    BEGIN
//    IF RadioDebugMode THEN Close (RadioDebugWrite);
    rig1.closedebug();
    rig2.closedebug();
    IF TalkDebugMode  THEN Close (TalkDebugWrite);
    END;



PROCEDURE Wait (DelayTimeMs: LONGINT);

VAR Ticks: LONGINT;

    BEGIN
    IF NOT ActiveKeyer.GetKeyerInitialized THEN
        BEGIN
        Delay (DelayTimeMs);
        Exit;
        END;

    Ticks := Round (DelayTimeMs / 1.68);

    IF (Ticks = 0) THEN Ticks := 1;
    DelayCount := Ticks;

    REPEAT MILLISLEEP UNTIL DelayCount = 0;
    END;



PROCEDURE K8CCBinFilePrint;

{ This routine will read in a NA format BIN file and produce a text file output }

VAR Exchange, CallSign, InputFileName, OutputFileName: STRING;
    FileRead: FILE;
    FileWrite: TEXT;
    Index, xResult, NumberQSOsFound: INTEGER;

    YearString, MonthString, DayString, HourString, MinuteString, SecondString, Band: Str20;
    FrequencyString, DateString, TimeString: Str40;

    UnixDate, Frequency: INT64;
    Year, Month, Day, Hour, Minute, Second: WORD;

    BEGIN
    ClearScreenAndTitle ('NA BIN FILE TO TEXT FILE CONVERTOR');
    WriteLn ('This routine will read in a NA format bin file and produce a text file.');
    WriteLn;

    InputFileName := GetResponse ('Enter NA binary filename (none to abort) : ');
    IF InputFileName = '' THEN Halt;

    Assign (FileRead, InputFileName);
    Reset  (FileRead, 1);

    IF DOSError <> 0 THEN
        BEGIN
        ReportError (InputFileName + ' not found.  Aborting');
        Halt;
        END;

    OutputFileName := GetResponse ('Enter text output filename (none to abort) : ');

    IF OutputFileName = '' THEN
        BEGIN
        Close (FileRead);
        Halt;
        END;

    OpenFileForWrite (FileWrite, OutputFileName);

    WriteLn (FileWrite, 'Conversion of ', InputFileName, ' to text.');
    WriteLn (FileWrite);

    { Read the first 400h bytes which is the header }

    WriteLn ('Reading in ', InputFileName, ' header');

    BlockRead (FileRead, NAFileHeader, SizeOf (NAFileHeader), xResult);

    WriteLn (xResult, ' bytes read');

    NumberQSOsFound := 0;

    WHILE NOT Eof (FileRead) DO
        BEGIN
        BlockRead (FileRead, NAQSORecord, SizeOf (NAQSORecord), xResult);

        WriteLn (xResult, ' bytes read');

        Callsign := '';
        Index := 0;

        WHILE (NAQSORecord [Index] > 0) AND (Index < $10) DO
            BEGIN
            Callsign := Callsign + Chr (NAQSORecord [Index]);
            Inc (Index);
            END;

        { We find the received exchange in the 8 bytes starting at $10 }

        Exchange := '';
        Index := $10;

        WHILE (NAQSORecord [Index] > 0) AND (Index < $18) DO
            BEGIN
            Exchange := Exchange + Chr (NAQSORecord [Index]);
            Inc (Index);
            END;

        { We find the band at location 18h }

        Index := $18;

        Band := '??';

        CASE NAQSORecord [Index] OF
            1: Band := '160';
            2: Band := '80';
            3: Band := '40';
            4: Band := '20';
            5: Band := '15';
            6: Band := '10';
            END;

        { Now we can find the frequency - starting at 22h }

        Frequency := (NAQSORecord [$22]) +
                     (NAQSORecord [$23] * $100) +
                     (NAQSORecord [$24] * $10000) +
                     (NAQSORecord [$25] * $1000000);

        { Make the Frequency MHz }

        Str (Frequency, FrequencyString);
        Insert ('.', FrequencyString, Length (FrequencyString) -5);

        { And now the unix date starting at 2Ah }

        UnixDate := (NAQSORecord [$2A]) +
                    (NAQSORecord [$2B] * $100) +
                    (NAQSORecord [$2C] * $10000) +
                    (NAQSORecord [$2D] * $1000000);

        Unix2Norm (UnixDate, Year, Month, Day, Hour, Minute, Second);

        Str (Year, YearString);
        Str (Month, MonthString);
        Str (Day, DayString);
        Str (Hour, HourString);
        Str (Minute, MinuteString);
        Str (Second, SecondString);

        IF Length (MonthString) < 2 THEN MonthString := '0' + MonthString;
        IF Length (DayString) < 2 THEN DayString := '0' + MonthString;

        DateString := YearString + MonthString + DayString;

        IF Length (HourString) < 2 THEN HourString := '0' + HourString;
        IF Length (MinuteString) < 2 THEN MinuteString := '0' + MinuteString;
        IF Length (SecondString) < 2 THEN SecondString := '0' + SecondString;

        TimeString := HourString + MinuteString + SecondString;

        WriteLn (Callsign, ' ', Exchange, ' ', Band, ' ', Frequency, ' ', Year, ' ', Month, ' ', Day, ' ', Hour, ' ', Minute, ' ', Second);

        WriteLn (FileWrite,
                 '<call:', Length (Callsign), '>', Callsign,
                 '<band:', Length (Band), '>', Band,
                 '<mode:2>CW',
                 '<qso_date:', Length (DateString), '>', DateString,
                 '<time_on:', Length (TimeString), '>', TimeString,
                 '<freq:', Length (FrequencyString), '>', FrequencyString,
                 '<eor>');

        Inc (NumberQSOsFound);
        END;

    Close (FileRead);
    Close (FileWrite);

    WriteLn ('There were ' , NumberQSOsFound, ' QSOs found and saved to ', OutputFileName);
    Halt;
    END;



    BEGIN
    K1EAInit;

    { Default values }
    DVKDelay := 0;


    RadioOneBandOutputStatus := NoBand;
    RadioTwoBandOutputStatus := NoBand;

    LastRadioOneFreq := 0; {KK1L: 6.71 Used LastRadioOneFreq here instead of LOGWIND.PAS}
    LastRadioTwoFreq := 0; {KK1L: 6.71 Used LastRadioTwoFreq here instead of LOGWIND.PAS}

    MultiUDPPort := -1;
    MultiUDPIP := '';

    StableRadio1Freq := 0; {KK1L: 6.71 Was -1}
    StableRadio2Freq := 0; {KK1L: 6.71 Was -1}

    StereoPinState   := False; {KK1L: 6.71}{KK1L: 6.73 Set to False. STEREO PIN HIGH did not work with default TRUE}
    StereoControlPin := 9;    {KK1L: 6.72}

    Radio1FrequencyAdder := 0;
    Radio2FrequencyAdder := 0;

    CPUKeyer.SetPTTTurnOnDelay(15);
    WinKey.SetPTTTurnOnDelay(15);
    YcccKey.SetPTTTurnOnDelay(15);
    IcomCommandPause       := 300;
    IcomRetries            := 5;   {KK1L: 6.72 Default number of tries to get an Ack from Icoms}
    Radio1IcomFilterByte   := 2;
    Radio2IcomFilterByte   := 2;
    RadioOneResponseTimeout := 0;
    RadioTwoResponseTimeout := 0;

    Radio1CommandDelay := 0;
    Radio2CommandDelay := 0;

    PollRadioOne                := True; {KK1L: 6.72 Allows polling to be turned off by radio while still allowing commands}
    PollRadioTwo                := True; {KK1L: 6.72 Allows polling to be turned off by radio while still allowing commands}
    BumpDelay := 10;
    BumpCount := 0;
    ReforkCount := 0;
    ReforkDelay := 600;

    DoingModem   := False;
    DoingMulti   := False;
    DoingPacket  := False;
    DoingRotator := False;
    DoingRTTY    := False;
    TimerInitialized := False;
    k1eatimerx := k1eatimer.create;
    addtimer(@k1eatimerx.timer);
    DVKControlKeyRecord := true;

    PreviousFootSwitchMode := SwapRadio;  { pretty safe }
    WeSentPing := False;
    END.
