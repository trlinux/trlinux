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

UNIT LogHelp;

{$O+}
{$V-}

INTERFACE

USES ctypes, Country9, LogSCP, LogK1EA, DOS, trCrt, SlowTree, Tree, LogGrid, LogWind;

CONST
    QTCFileName = 'QTC.DAT';
    QTCListFileName = 'QTCLIST.DAT';

TYPE
    HelpSubject = (NoSubject);

    TabModeType = (NormalTabMode, ControlFTabMode);

    KeyboardFileRecord = RECORD
        FileID: CINT;
        FileName: STRING;
        END;

    KeyStatusRecord = RECORD
        KeyPressedCode: LONGINT;   { Remembered KB_Code }
        KeyChar: CHAR;             { Character for ReadKey }
        ExtendedKey: BOOLEAN;      { Indicates that the character is from an extended key }
        KeyPressed: BOOLEAN;       { Indicates that we have a key ready to share }

        ExtendedKeyNullSent: BOOLEAN;  { Indicates if the null return for an extended key has been sent }

        { These remember which keys have been pressed and not yet released }

        LeftShiftKeyPressed:    BOOLEAN;
        RightShiftKeyPressed:   BOOLEAN;
        LeftAltKeyPressed:      BOOLEAN;
        RightAltKeyPressed:     BOOLEAN;
        LeftControlKeyPressed:  BOOLEAN;
        RightControlKeyPressed: BOOLEAN;
        END;

    FileRecord = RECORD  { This is the data record that we read off of the keyboard "files"  }
        Sec:  QWORD;
        USec: QWORD;
        KB_Type: WORD;
        KB_Code: WORD;
        KB_Value: LONGINT;
        END;

VAR
    ConfirmEditChanges: BOOLEAN;
    R1KeyboardID: CINT;
    R2KeyboardID: CINT;
    TabMode:            TabModeType;
    UserNameString:     Str40;
    VideoGameLength:    INTEGER;

    PROCEDURE AddReminder;
    PROCEDURE Bin64Decode;
    PROCEDURE CheckForName;
    PROCEDURE CoaxLength;
    PROCEDURE ComputeGridDistance;
    PROCEDURE ContextHelp (Subject: HelpSubject);
    PROCEDURE DisplayCountryInformation (FileName: Str80; Call: CallString);

    PROCEDURE EditWindowEditor (VAR EditLines: LogEntryArray;
                                CursorX: INTEGER; CursorY: INTEGER;
                                VAR DataChanged: BOOLEAN);

    PROCEDURE FreeStartUpScreen;
    PROCEDURE HexDump;
    PROCEDURE HexConvert;
    PROCEDURE Inductance;
    PROCEDURE KeyBoardTest;
    PROCEDURE LoadQTCDataFile;
    PROCEDURE LoopBackTest;
    PROCEDURE PacketMess;
    PROCEDURE PacketSimulate;
    PROCEDURE PassThrough;
    PROCEDURE PortToFile;
    PROCEDURE PutUpHelpMenu (UpdateTimeAndRate: BOOLEAN);
    PROCEDURE SaveQTCDataFile;
    PROCEDURE SetAlarm;
    PROCEDURE ShowIOPorts;
    PROCEDURE ShowKeyCodes;
    PROCEDURE StartUpHelp;
    PROCEDURE SunriseSunset;
    PROCEDURE TcpTest;
    PROCEDURE TellMeMyGrid;
    PROCEDURE UDPSend;
    PROCEDURE UDPRX;
    PROCEDURE UUDecode;
    PROCEDURE ViewLogFile;
    PROCEDURE ViewRadioDebug;

IMPLEMENTATION

Uses LogCfg,memlinux,communication,keycode,beep,radio,portname,timer, Sockets, UnixType, BaseUnix;

CONST
    PageBufferSize = BigWIndowRX * (BigWindowRY - BigWindowLY + 2);
    MaxBuffers = 100;

TYPE
    PageBuffer = RECORD
        List: ARRAY [0..PageBufferSize - 1] OF CHAR;
        NumberChars: INTEGER;
        END;

    PageBufferPointer = ^PageBuffer;

VAR
    DisplayedBuffer: INTEGER;
    FirstBuffer:     INTEGER;
    LogFileRead:     TEXT;
    NumberBuffers:   INTEGER;
    TextBuffer:      ARRAY [0..MaxBuffers - 1] OF PageBufferPointer;

    UDPReceiveBuffer: ARRAY [0..4095] OF Char;

function serialaddress(i: integer):integer;cdecl;external;
function paralleladdress(i: integer):integer;cdecl;external;



FUNCTION SendN4OGWBandMapCall (VAR Socket: LONGINT; Call: CallString; FrequencyString: STRING): BOOLEAN;

VAR BytesSent: INTEGER;
    SendString: STRING;

    BEGIN

    { Build command string }

    SendString := 'a ';  { a = add call to bandmap - we leave the length blank for now }

    SendString := SendString + Call + ',' + FrequencyString + ',' + Chr ($FF) + Chr (0) + Chr ($FF) +
                                                                    Chr (1) + Chr (0) + Chr (1) + Chr (1);

    SendString [2] := Chr (Length (SendString) - 2);

    BytesSent := fpsend (Socket, @SendString [1], Length (SendString), 0);

    IF BytesSent <> Length (SendString) THEN
        BEGIN
        WriteLn ('Send error!!');
        WaitForKeyPressed;
        SendN4OGWBandMapCall := False;
        Exit;
        END;

    SendN4OGWBandMapCall := True;
    END;



FUNCTION SendRTLTCPData (VAR Socket: LONGINT; SendData: STRING): BOOLEAN;

{ Much like SendTCPData - but will interpret the first character as the command,
  insert a length byte and if SendData has data - send that }

VAR BytesSent: INTEGER;
    SendString: STRING;

    BEGIN
    IF SendData = '' THEN Exit;

    SendString := SendData [1];

    Delete (SendData, 1, 1);

    SendString := SendString + Chr (Length (SendData)) + SendData;

    BytesSent := fpsend (Socket, @SendString [1], Length (SendString), 0);

    IF BytesSent <> Length (SendString) THEN
        BEGIN
        WriteLn ('Send error!!  Unable to send ', SendData);
        WaitForKeyPressed;
        SendRTLTCPData := False;
        Exit;
        END;

    SendRTLTCPData := True;
    END;


FUNCTION SendTCPData (VAR Socket: LONGINT; SendData: STRING): BOOLEAN;

VAR BytesSent: INTEGER;

    BEGIN
    BytesSent := fpsend (Socket, @SendData [1], Length (SendData), 0);

    IF BytesSent <> Length (SendData) THEN
        BEGIN
        WriteLn ('Send error!!  Unable to send ', SendData);
        WaitForKeyPressed;
        SendTCPData := False;
        Exit;
        END;

    SendTCPData := BytesSent = Length (SendData);
    END;


FUNCTION OpenTCPPort (VAR Socket: LONGINT; IPAddress: STRING; PortNumber: LONGINT): BOOLEAN;

VAR SocketAddr: TINetSockAddr;
    ConnectResult: INTEGER;

    BEGIN
    Socket := fpSocket (AF_INET, SOCK_STREAM, 0);  { TCP port }

    SocketAddr.sin_family := AF_INET;
    SocketAddr.sin_port := htons (PortNumber);
    SocketAddr.sin_addr := StrToNetAddr (IPAddress);

    ConnectResult := fpConnect (Socket, @SocketAddr, SizeOf (SocketAddr));

    IF ConnectResult <> 0 THEN
        BEGIN
        WriteLn ('Unable to connect to port ', PortNumber);
        WaitForKeyPressed;
        OpenTCPPort := False;
        Exit;
        END;

    OpenTCPPort := ConnectResult = 0;
    END;




PROCEDURE SendStringToN4OGW (SocketAddress: LONGINT; SendString: STRING);

    BEGIN
    fpsend (SocketAddress, @SendString [1], Length (SendString), 0);
    END;


PROCEDURE SetCenterFrequency (SocketAddress: LONGINT; FrequencyString: STRING);

{ Sets the displayed center frequency of the N4OGW bandmap }

VAR SendString: STRING;

    BEGIN
    SendString := 'f' + Chr (Length (FrequencyString)) + FrequencyString;
    SendStringToN4OGW (SocketAddress, SendString);
    END;



PROCEDURE ListenToUDP;

VAR
   SocketAddr	     : TINetSockAddr;
   Socket : LONGINT;
   rc		     : INTEGER;
   FDS		     : Tfdset;
   msg		     : string[255];
   i		     : INTEGER;

BEGIN
   Socket := fpSocket (AF_INET, SOCK_DGRAM, IPPROTO_UDP);

   if (Socket = -1) then
      WriteLn('Error from socket');

   SocketAddr.sin_family := AF_INET;
   SocketAddr.sin_port := htons (45454);
   SocketAddr.sin_addr.s_addr :=  INADDR_ANY;

   rc := fpBind (Socket, @SocketAddr, sizeof(SocketAddr));

   if rc <> 0 then
      WriteLn('Error from fpBind');

   WriteLn ('going to listen');

   for i := 1 to 10 do
      begin
         Write (i, ' ');
         REPEAT
             Fpfd_zero (FDS);
             FpFd_set(Socket,FDS);
             rc := fpSelect(Socket+1,@FDS,nil,nil,0);

             if (rc = -1) then
                WriteLn('Error from fpSelect');
         UNTIL Fpfd_isset (Socket,FDS) > 0;

      	 rc := fprecv(Socket, @msg[1], 255, 0);
         if rc = -1 then
	    begin
	    WriteLn('Error from fpRecv');
	       break;
	    end;
	 WriteLn('Msg length=',rc);
	 SetLength(msg, rc);
	 WriteLn(msg);

         if KeyPressed THEN
             BEGIN
             ReadKey;

             WriteLn ('paused');

             REPEAT UNTIL KeyPRessed;
             ReadKey;
             END;

      end;

    END;



PROCEDURE TcpTest;

VAR IPAddress: Str20;
    Port: LONGINT;
    FrequencyString, Callsign: STRING;
    SocketAddress: LONGINT;
    Key: CHAR;

    BEGIN
    ClearScreenAndTitle ('N4OGW BANDMAP RTL TCP TESTING');
    WriteLn;

    IPAddress := GetResponse ('Enter IP address : ');
    Port := GetValue ('Enter Port : ');

    IF NOT OpenTCPPort (SocketAddress, IPAddress, Port) THEN
        BEGIN
        WriteLn ('Unable to open port ', Port);
        WaitForKeyPressed;
        Exit;
        END;

    REPEAT
       WriteLn ('a - mark callsign on bandmap');
       WriteLn ('f - set center frequency of bandmap');
       WriteLn ('l - listen to UDP');
       WriteLn ('x - Exit');

       Key := UpCase (GetKey ('Enter command : '));
       IF (Key = EscapeKey) OR (Key = 'X') THEN Exit;

       CASE Key OF
           'A': BEGIN
                CallSign := GetResponse ('Enter callsign : ');
                FrequencyString := GetResponse ('Enter Frequency : ');
                SendN4OGWBandMapCall (SocketAddress, Callsign, FrequencyString);
                END;

           'F': BEGIN
                FrequencyString := GetResponse ('Enter center frequency : ');
                SetCenterFrequency (SocketAddress, FrequencyString);
                END;

           'L': BEGIN
                ListenToUDP;
                END;

           END;  { of case Key }

    UNTIL False;
    END;



PROCEDURE TellMeMyGrid;

VAR LatString, LonString: Str40;
    xResult: INTEGER;
    Lat, Lon: REAL;

    BEGIN
    WriteLn ('Okay, I will tell you the grid of a given lat/lon.');

    REPEAT
        WriteLn;
        LatString := GetResponse ('Enter lat (minus is south - none to quit) : ');
        IF LatString = '' THEN Exit;
        Val (LatString, Lat, xResult);
        IF xResult <> 0 THEN Exit;

        LonString := GetResponse ('Enter lon (minus is east) : ');
        IF LonString = '' THEN Exit;
        Val (LonString, Lon, xResult);
        IF xResult <> 0 THEN Exit;

        WriteLn ('Grid is ', ConvertLatLonToGrid (Lat, Lon));
    UNTIL False;
    END;

PROCEDURE UUDecode;

VAR OutFileName, InputfileName: Str80;
    CharacterPointer: INTEGER;
    FileRead: TEXT;
    FileWrite: FILE;
    FileString: Str160;
    Key: CHAR;
    OutputByte1, OutputByte2, OutputByte3: BYTE;

    BEGIN
    IF ParamStr (2) = '' THEN
        InputFileName := GetResponse ('Enter file to uudecode : ')
    ELSE
        InputFileName := Paramstr (2);

    IF InputFileName = '' THEN Exit;

    IF NOT OpenFileForRead (FileRead, InputFileName) THEN Exit;

    IF NOT Eof (FileRead) THEN ReadLn (FileRead, FileString);

    WHILE UpperCase (Copy (FileString, 1, 6)) <> 'BEGIN ' DO
        BEGIN
        ReadLn (FileRead, FileString);

        IF Eof (FileRead) THEN
           BEGIN
           Close (FileRead);
           Exit;
           END;
        END;

   { We have found the begin statement }

   FileString := UpperCase (FileString);
   FileString := PostcedingString (FileString, 'BEGIN ');
   RemoveFirstString (FileString);
   OutFileName := RemoveFirstString (FileString);

   IF OutFileName = '' THEN
       BEGIN
       Close (FileRead);
       Exit;
       END;

       { See if output file exists, and if so, make sure overwrite is okay }

   WriteLn ('Output file = ', OutFileName);

   IF FileExists (OutFileName) THEN
       BEGIN
       REPEAT
       Key := UpCase (GetKey (OutFileName + ' already exists.  Overwrite? (Y/N/) : '));

       IF (Key = EscapeKey) OR (Key = 'N') THEN
           BEGIN
           Close (FileRead);
           Exit;
           END;

       UNTIL Key = 'Y';
       WriteLn;
       END
   ELSE
       WriteLn ('Output file = ', OutFileName);

   { Open output file }

   Assign (FileWrite, OutFileName);
   ReWrite (FileWrite, 1);

   WHILE NOT Eof (FileRead) DO
       BEGIN
       ReadLn (FileRead, FileString);

       IF (FileString = '') OR (UpperCase (FileString) = 'END') THEN Continue;

       IF NOT (FileString [1] IN [' ', '`']) THEN
           BEGIN
           Delete (FileString, 1, 1);  { Get rid of length character }

           FOR CharacterPointer := 1 TO Length (FileString) DO
               BEGIN
               IF NOT (FileString [CharacterPointer] IN [' '..'`']) THEN
                   BEGIN
                   Close (FileRead);
                   Close (FileWrite);
                   ReportError ('Illegal character found!!');
                   WriteLn (FileString);
                   Exit;
                   END;

               IF FileString [CharacterPointer] = '`' THEN
                   FileString [CharacterPointer] := ' ';
               END;

           { We have legal characters - process 4 bytes at a time }

           WHILE FileString <> '' DO
               BEGIN

               { Suppressed space at end of line protetion }

               WHILE Length (FileString) < 4 DO
                   FileString := FileString + ' ';

               OutputByte1 := ((Ord (FileString [1]) - 32) SHL 2) + ((Ord (FileString [2]) - 32) SHR 4);
               OutputByte2 := ((Ord (FileString [2]) - 32) SHL 4) + ((Ord (FileString [3]) - 32) SHR 2);
               OutputByte3 := ((Ord (FileString [3]) - 32) SHL 6) + ((Ord (FileString [4]) - 32));

               BlockWrite (FileWrite, OutputByte1, 1);
               BlockWrite (FileWrite, OutputByte2, 1);
               BlockWrite (FileWrite, OutputByte3, 1);

               Delete (FileString, 1, 4);
               END;
           END;
       END;

    Close (FileWrite);
    Close (FileRead);
    END;



PROCEDURE Bin64Decode;

VAR N: INTEGER;
    T: ARRAY [0..255] OF BYTE;
    InputFile, OutputFile: Str40;
    FileRead:  TEXT;
    FileWrite: FILE;
    FileString: Str160;
    NumberBytes: LONGINT;
    ByteValue: INTEGER;
    CharSet: Str80;
    SaveByte: BYTE;
    Started: BOOLEAN;
    LeftOverChars: Str20;

    BEGIN
    IF ParamStr (2) = '' THEN
        InputFile := GetResponse ('Enter file to decode : ')
    ELSE
        InputFile := Paramstr (2);

    IF InputFile = '' THEN Exit;

    CharSet := 'ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/';

    FOR N := 0 TO 255 DO T [N] := 0;
    FOR N := 0 TO 63 DO T [Ord (CharSet [N+1])] := N;

    NumberBytes := 0;
    OutputFile := '';

    IF OpenFileForRead (FileRead, InputFile) THEN
        BEGIN
        WHILE NOT Eof (FileRead) DO
            BEGIN
            ReadLn (FileRead, FileString);
            FileString := UpperCase (FileString);
            WriteLn (FileString);

            IF StringHas (FileString, 'NAME=') THEN
                BEGIN
                OutputFile := PostcedingString (FileString, 'NAME=');

                IF OutputFile [1] = '"' THEN
                    Delete (OutputFile, 1, 1);

                IF StringHas (OutputFile, '"') THEN
                    OutputFile := PrecedingString (OutputFile, '"')
                ELSE
                    OutputFile := PrecedingString (OutputFile, ';');

                WriteLn ('Output file command found = ', OutputFile);
                END;

            IF (StringHas (FileString, 'CONTENT-TRANSFER-ENCOD') AND
                StringHas (FileString, 'BASE64')) THEN
                BEGIN
                ReadLn (FileRead, FileString);

                FileString := UpperCase (FileString);

                IF Stringhas (FileString, 'NAME=') THEN
                    BEGIN
                    OutputFile := PostcedingString (FileString, 'NAME=');

                    IF OutputFile [1] = '"' THEN
                        Delete (OutputFile, 1, 1);

                    IF StringHas (OutputFile, '"') THEN
                        OutputFile := PrecedingString (OutputFile, '"')
                    ELSE
                        OutputFile := PrecedingString (OutputFile, ';');

                    WriteLn ('Output file command found = ', OutputFile);
                    END;

                IF OutputFile = '' THEN
                    BEGIN
                    OutputFile := GetResponse ('Output file name = ');

                    IF OutputFile = '' THEN
                        BEGIN
                        Close (FileRead);
                        Exit;
                        END;
                    END;

                Assign  (FileWrite, OutputFile);
                ReWrite (FileWrite, 1);

                Started := False;
                LeftOverChars := '';

                WHILE NOT Eof (FileRead) DO
                    BEGIN
                    ReadLn (FileRead, FileString);

                    GetRidOfPrecedingSpaces (FileString);
                    GetRidOfPostcedingSpaces (FileString);

                    IF Started AND (FileString = '') THEN
                        BEGIN
                        Close (FileWrite);
                        Close (FileRead);
                        WriteLn (NumberBytes, ' bytes saved to ', OutputFile);
                        Exit;
                        END;

                    IF (Length (FileString) > 40) AND (NOT StringHas (FileString, '=')) THEN
                        Started := True;

                    IF Started THEN
                        BEGIN
                        FileString := LeftOverChars + FileString;

                        WHILE Length (FileString) >= 4 DO
                            BEGIN
                            ByteValue := T [Ord (FileString [1])];

                            { Push six bits to the left }

                            ByteValue := ByteValue * 64;

                            { Fill in next six bits }

                            ByteValue := ByteValue + T [Ord (FileString [2])];

                            { Four more shifts to get first byte in hi byte }

                            ByteValue := ByteValue * 16;

                            { Save first byte }

                            SaveByte := Hi (ByteValue);
                            BlockWrite (FileWrite, SaveByte, 1);

                            { Push two more places to make room for six bits }

                            ByteValue := ByteValue *  4;

                            { Get next 6 bits }

                            ByteValue := ByteValue + T [Ord (FileSTring [3])];

                            { Push 6 times to make second byte }

                            ByteValue := ByteValue * 64;

                            { Save second byte }

                            SaveByte := Hi (ByteValue);
                            BlockWrite (FileWrite, SaveByte, 1);

                            { Get last 6 bits and you have the byte in Lo }

                            ByteValue := ByteValue + T [Ord (FileString [4])];

                            { Save third byte }

                            SaveByte := Lo (ByteValue);
                            BlockWrite (FileWrite, SaveByte, 1);

                            { Delete the bits we have processed }

                            Delete (FileString, 1, 4);
                            NumberBytes := NumberBytes + 3;
                            END;

                        LeftOverChars := FileString;
                        END;
                    END;
                Close (FileWrite);
                END;
            END;
        Close (FileRead);
        WriteLn (NumberBytes, ' bytes saved to ', OutputFile);
        END;
    END;



PROCEDURE LastQTCSent (VAR Call: Callstring; VAR Time: Str20; VAR QSONumber: INTEGER);

VAR TempString, LastFirstString, LastSecondString, FileString: Str80;
    FileRead: TEXT;

    BEGIN
    NumberQTCBooksSent := 0;

    IF OpenFileForRead (FileRead, QTCFileName) THEN
        BEGIN
        WHILE NOT Eof (FileRead) DO
            BEGIN
            ReadLn (FileRead, FileString);

            GetRidOfPostcedingSpaces (FileString);

            IF FileString = '' THEN Continue;

            IF Copy (FileString, 1, 3) = 'QTC' THEN
                BEGIN
                Inc (NumberQTCBooksSent);
                LastFirstString := '';
                LastSecondString := '';
                Continue;
                END;

            TempString := Copy (FileString, 1, 40);

            IF (Copy (TempString, 1, 3) = ' 1:') OR
               (Copy (TempString, 1, 3) = ' 2:') OR
               (Copy (TempString, 1, 3) = ' 3:') OR
               (Copy (TempString, 1, 3) = ' 4:') OR
               (Copy (TempString, 1, 3) = ' 5:') THEN
                   BEGIN
                   RemoveFirstString (TempString);
                   LastFirstString := TempString;
                   END;

            TempString := Copy (FileString, 41, 30);

            IF (Copy (TempString, 1, 3) = ' 6:') OR
               (Copy (TempString, 1, 3) = ' 7:') OR
               (Copy (TempString, 1, 3) = ' 8:') OR
               (Copy (TempString, 1, 3) = ' 9:') OR
               (Copy (TempString, 1, 3) = '10:') THEN
                   BEGIN
                   RemoveFirstString (TempString);
                   LastSecondString := TempString;
                   END;
            END;

        Close (FileRead);

        IF LastSecondString <> '' THEN
            BEGIN
            Time      := RemoveFirstString (LastSecondString);
            Call      := RemoveFirstString (LastSecondString);
            QSONumber := RemoveFirstLongInteger (LastSecondString);
            END
        ELSE
            BEGIN
            Time      := RemoveFirstString (LastFirstString);
            Call      := RemoveFirstString (LastFirstString);
            QSONumber := RemoveFirstLongInteger (LastFirstString);
            END;

        Insert (':', Time, 3);

        Exit;
        END;

    Call := '';
    Time := '';
    QSONumber := 0;
    END;



FUNCTION GetLogEntryQSONumberReceived (FileString: Str80): INTEGER;

VAR Exchange: Str40;
    QSONumber, xResult: INTEGER;

    BEGIN
    Exchange := GetLogEntryExchangeString (FileString);
    GetRidOfPrecedingSpaces (Exchange);
    Exchange := PostcedingString (Exchange, ' ');
    GetRidOfPrecedingSpaces (Exchange);
    Exchange := PostcedingString (Exchange, ' ');
    GetRidOfPrecedingSpaces  (Exchange);
    GetRidOfPostcedingSpaces (Exchange);
    Val (Exchange, QSONumber, xResult);

    IF xResult = 0 THEN
        GetLogEntryQSONumberReceived := QSONumber
    ELSE
        GetLogEntryQSONumberReceived := 0;
    END;



PROCEDURE LoadQTCDataFile;

VAR Band: BandType;
    Mode: ModeType;
    FileRead: TEXT;
    LastQTCTime: Str20;
    FileString: Str80;
    QSOPoints, LastQTCQSONumber: INTEGER;
    LogQSONumber, LogTime: INTEGER;
    Call, LogCall, LastQTCCall: CallString;
    Started: BOOLEAN;

    BEGIN
    IF MyContinent <> Europe THEN New (PendingQTCArray);
    New (QTCDataArray);

    NumberQTCStations := 0;

    IF OpenFileForRead (FileRead, QTCListFileName) THEN
        BEGIN
        WHILE NOT Eof (FileRead) DO
            BEGIN
            ReadLn (FileRead, Call);
            BigCompressFormat (Call, QTCDataArray ^[NumberQTCStations].Call);
            ReadLn (FileRead, QTCDataArray ^[NumberQTCStations].NumberQTCs);
            Inc (NumberQTCStations);
            END;

        Close (FileRead);
        END;

    IF MyContinent <> Europe THEN  { We are sending QTCs }
        BEGIN
        New (PendingQTCArray);

        TotalNumberQTCsProcessed;  { TotalNumberQTCs is a FUNCTION }
        NextQTCToBeSent  := 0;
        NextQTCToBeAdded := 0;
        NumberQTCBooksSent := 0;

        { Find out callsign, time and QSO Number of last QTC sent }

        LastQTCSent (LastQTCCall, LastQTCTime, LastQTCQSONumber);

        Started := LastQTCCall = '';    { None sent yet }

        { Okay - read in QTC data from LOG file }

        IF OpenFileForRead (FileRead, LogFileName) THEN
            BEGIN
            WHILE NOT Eof (FileRead) DO
                BEGIN

                ReadLn (FileRead, FileString);

                Band := GetLogEntryBand (FileString);
                Mode := GetLogEntryMode (FileString);
                QSOPoints := GetLogEntryQSOPoints (FileString);

                IF (Band <> NoBand) AND (Mode <> NoMode) AND (QSOPoints > 0) THEN
                    BEGIN
                    LogCall      := GetLogEntryCall (FileString);
                    LogQSONumber := GetLogEntryQSONumberReceived (FileString);
                    LogTime      := GetLogEntryIntegerTime (FileString);

                    IF Started THEN
                        AddQSOToPendingQTCList (LogTime, LogCall, LogQSONumber)
                    ELSE
                        IF (LogCall = LastQTCCall) AND (LogQSONumber = LastQTCQSONumber) THEN
                            Started := True;
                    END;

                END;

            Close (FileRead);
            END;
        END;
    END;



PROCEDURE SaveQTCDataFile;

VAR FileWrite: TEXT;
    Station: INTEGER;

    BEGIN
    IF NumberQTCStations > 0 THEN
        IF OpenFileForWrite (FileWrite, QTCListFileName) THEN
            BEGIN
            FOR Station := 0 TO NumberQTCStations - 1 DO
                BEGIN
                WriteLn (FileWrite, BigExpandedString (QTCDataArray ^[Station].Call));
                WriteLn (FileWrite, QTCDataArray ^[Station].NumberQTCs);
                END;
            Close (FileWrite);
            END;
    END;


PROCEDURE AddReminder;

VAR TimeString, DayString, DateString, ReminderString: Str80;
    FileWrite: TEXT;

    BEGIN
    IF NumberReminderRecords >= MaximumReminderRecords THEN
        BEGIN
        SaveSetAndClearActiveWindow (QuickCommandWindow);
        Write ('Sorry, you have used up all your reminders!!');
        Delay (2000);
        RemoveAndRestorePreviousWindow;
        Exit;
        END;

    TimeString := QuickEditResponse ('Enter time for reminder (XX:XX) : ', 12);
    IF (TimeString = EscapeKey) OR (Copy (TimeString, 3, 1) <> ':') THEN Exit;
    Delete (TimeString, 3, 1);

    IF NOT StringIsAllNumbers (TimeString) THEN Exit;
    IF Length (TimeString) <> 4 THEN Exit;

    DateString := UpperCase (QuickEditResponse ('Enter day or date : ', 12));
    IF (DateString = '') OR (DateString = EscapeKey) THEN Exit;

    IF NumberReminderRecords = 0 THEN New (Reminders);

    Reminders^ [NumberReminderRecords].DateString := '';
    Reminders^ [NumberReminderRecords].DayString  := '';
    Reminders^ [NumberReminderRecords].Alarm := False;

    Val (TimeString, Reminders^ [NumberReminderRecords].Time);

    IF StringHas (UpperCase (DateString), 'ALARM') THEN
        BEGIN
        Reminders^ [NumberReminderRecords].Alarm := True;
        DateString := BracketedString (DateString, '', 'ALARM');
        END;

    GetRidOfPostcedingSpaces (DateString);
    DateString := UpperCase (DateString);



    IF StringHas (DateString, '-') THEN
        BEGIN
        CASE Length (DateString) OF
            8: IF (DateString [2] <> '-') OR (DateString [6] <> '-') THEN
                   BEGIN
                   SaveSetAndClearActiveWindow (QuickCommandWindow);
                   Write ('Invalid date!!');
                   Delay (1000);
                   RestorePreviousWindow;
                   Exit;
                   END
               ELSE
                   DateString := '0' + DateString;

            9: IF (DateString [3] <> '-') OR (DateString [7] <> '-') THEN
                   BEGIN
                   SaveSetAndClearActiveWindow (QuickCommandWindow);
                   Write ('Invalid date!!');
                   Delay (1000);
                   RestorePreviousWindow;
                   Exit;
                   END;

            ELSE
                BEGIN
                SaveSetAndClearActiveWindow (QuickCommandWindow);
                Write ('Invalid date!!');
                Delay (1000);
                RestorePreviousWindow;
                Exit;
                END;
            END;    { of case }

        Reminders^ [NumberReminderRecords].DateString := DateString;
        END
    ELSE
        BEGIN
        IF Copy (DateString, 1, 2) = 'MO' THEN DateString := 'MONDAY';
        IF Copy (DateString, 1, 2) = 'TU' THEN DateString := 'TUESDAY';
        IF Copy (DateString, 1, 2) = 'WE' THEN DateString := 'WEDNESDAY';
        IF Copy (DateString, 1, 2) = 'TH' THEN DateString := 'THURSDAY';
        IF Copy (DateString, 1, 2) = 'FR' THEN DateString := 'FRIDAY';
        IF Copy (DateString, 1, 2) = 'SA' THEN DateString := 'SATURDAY';
        IF Copy (DateString, 1, 2) = 'SU' THEN DateString := 'SUNDAY';

        DayString := Copy (DateString, Length (DateString) - 2, 3);

        IF (DayString <> 'DAY') AND (DateString <> 'ALL') AND (DateString <> 'TMW') THEN
            BEGIN
            SaveSetAndClearActiveWindow (QuickCommandWindow);
            Write ('Invalid date!!');
            Delay (1000);
            RestorePreviousWindow;
            Exit;
            END;

        IF DateString = 'TODAY' THEN DateString := UpperCase (GetDayString);
        IF DateString = 'TMW'   THEN DateString := UpperCase (GetTomorrowString);

        Reminders^ [NumberReminderRecords].DayString := DateString;
        END;

    ReminderString := QuickEditResponse ('Msg = ', 75);
    IF (ReminderString = '') OR (ReminderString = EscapeKey) THEN Exit;

    Reminders^ [NumberReminderRecords].Message := ReminderString;
    Inc (NumberReminderRecords);



    SaveSetAndClearActiveWindow (QuickCommandWindow);
    Write ('Reminder number ', NumberReminderRecords, ' added on ');
    Write (Reminders^ [NumberReminderRecords - 1].DateString);
    Write (Reminders^ [NumberReminderRecords - 1].DayString);
    Write (' at ');
    IF Reminders^ [NumberReminderRecords - 1].Time < 1000 THEN
        Write ('0', Reminders^ [NumberReminderRecords - 1].Time)
    ELSE
        Write (Reminders^ [NumberReminderRecords - 1].Time);

    Delay (2000);

    IF OpenFileForAppend (FileWrite, LogConfigFileName) THEN
        BEGIN
        WriteLn (FileWrite, ';   Reminder added by operator on line');
        Write (FileWrite, 'REMINDER = ');
        Write (FileWrite, TimeString, ' ON ');
        Write (FileWrite, Reminders^ [NumberReminderRecords - 1].DateString);
        Write (FileWrite, Reminders^ [NumberReminderRecords - 1].DayString);
        Write (FileWrite, ' ');
        IF Reminders^ [NumberReminderRecords - 1].Alarm THEN
            Write (FileWrite, 'ALARM');
        WriteLn (FileWrite);
        WriteLn (FileWrite, Reminders^ [NumberReminderRecords - 1].Message);
        Close (FileWrite);
        END;

    RemoveAndRestorePreviousWindow;
    END;



PROCEDURE CheckForName;

VAR FileRead, FileWrite: TEXT;
    Directory, CityString, AddressString: Str80;

    BEGIN
    Directory := FindDirectory ('NAME.DAT');

    IF Directory = '' THEN Directory := FindDirectory ('trlog');

    IF OpenFileForRead (FileRead, Directory  + DirectorySeparator + 'NAME.DAT') THEN
        BEGIN
        ReadLn (FileRead, UserNameString);
        WriteLn ('TR Program registered to ', UserNameString);
        Close (FileRead);
        END
    ELSE
        BEGIN
        Directory := FindDirectory ('trlog');

        UserNameString := GetResponse ('Please enter your name and call : ');
        AddressString := GetResponse ('Please enter your street address: ');
        CityString := GetResponse ('Please enter your city and state/province/country: ');

        IF UserNameString = '' THEN Halt;

        OpenFileForWrite (FileWrite, Directory + 'NAME.DAT');
        WriteLn (FileWrite, UserNameString);
        WriteLn (FileWrite, AddressString);
        WriteLn (FileWrite, CityString);
        Close (FileWrite);
        END;
    END;

PROCEDURE LoopBackTest;

VAR Key, RXChar: CHAR;
    BaudString: Str20;
    BaudRate: LONGINT;
    SevenBitMode: BOOLEAN;
    Parity: ParityType;
    FileWrite: FILE;
    dev: str80;
    p : serialportx;

    BEGIN
    ClrScr;
    TextColor (Yellow);
    WriteLnCenter ('SERIAL PORT LOOP BACK TEST');
    WriteLn;
    TextColor (Cyan);
    WriteLn ('This procedure will test the serial port to see if it appears to be working.');
    WriteLn ('It can also be used as a primative dumb terminal for testing TNCs and the');
    WriteLn ('like.  The data you get back will be saved in the binary file LOOPBACK.BIN');
    WriteLn;
    WriteLn ('Please connect pin 2 to pin 3 if you are doing a loopback test.');
    WriteLn;

    dev := getresponse('Enter device name for serial port: ');

    REPEAT
        BaudString := UpperCase (GetResponse ('Baud rate (300, 1200, 2400, 4800, 9600, 19200 or 57600) : '));
        IF BaudString = '' THEN Exit;
    UNTIL (BaudString =  '300') OR (BaudString = '1200') OR
          (BaudString = '2400') OR (BaudString = '4800') OR
          (BaudString = '9600') OR (BaudString = '19200') OR
          (BaudString = '57600');

    Val (BaudString, BaudRate);

    REPEAT
        Key := UpCase (GetKey ('7 or 8 bits? : '));
        IF Key = EscapeKey THEN Exit;
    UNTIL (Key = '7') OR (Key = '8');
    WriteLn;

    SevenBitMode := Key = '7';

    REPEAT
        Key := UpCase (GetKey ('(E)ven, (O)dd or (N)o parity? (E/O/N) : '));
        IF Key = EscapeKey THEN Exit;
    UNTIL (Key = 'E') OR (Key = 'O') OR (Key = 'N');
    WriteLn;

    CASE Key OF
        'E': Parity := EvenParity;
        'O': Parity := OddParity;
        'N': Parity := NoParity;
        END;

    p := serialportx.create(dev);
    IF SevenBitMode THEN
        p.setparams(BaudRate,7,Parity,1)
    ELSE
        p.setparams(BaudRate,8,Parity,2);

    WriteLn;
    WriteLn ('Okay, you are all set.  Press ESCAPE to stop.');
    WriteLn;

    Assign (FileWrite, 'LOOPBACK.BIN');
    Rewrite (FileWrite, 1);

    REPEAT
        IF KeyPressed THEN
            BEGIN
            Key := ReadKey;

            IF Key = EscapeKey THEN
                BEGIN
                Close (FileWrite);
                Exit;
                END;

            p.putchar(Key);
            END;

        IF p.CharReady THEN
            BEGIN
            RXChar := p.ReadChar;
            BlockWrite (FileWrite, RXChar, 1);

            IF SevenBitMode THEN
                RXChar := Chr (Ord (RXChar) AND $7F);

            Write (RXChar);
            END;

    UNTIL False;
    END;



PROCEDURE PortToFile;

VAR Key: CHAR;
    FileName, BaudString: Str20;
    FileWrite: FILE;
    xResult, BaudRate: LONGINT;
    RChar: CHAR;
    dev: str80;
    p : serialportx;

    BEGIN
    ClrScr;
    TextColor (Yellow);
    WriteLnCenter ('PORT TO FILE');
    WriteLn;
    TextColor (Cyan);
    WriteLn ('This procedure will take whatever data is coming in on the serial port ');
    WriteLn ('specified and dump it into a file.  Any keys pressed will be sent to the');
    WriteLn ('the port.');
    WriteLn;

    dev := getresponse('Enter device name for serial port to test: ');

    WriteLn;

    REPEAT
        BaudString := UpperCase (GetResponse ('Enter baud rate : '));
        IF BaudString = '' THEN Exit;
    UNTIL (BaudString =  '300') OR (BaudString = '1200') OR
          (BaudString = '2400') OR (BaudString = '4800') OR
          (BaudString = '9600');

    WriteLn;

    FileName := GetResponse ('Enter filename to save data to : ');

    IF FileName = '' THEN Exit;

    Assign  (FileWrite, Filename);
    ReWrite (FileWrite, 1);


    Val (BaudString, BaudRate, xResult);

    p := serialportx.create(dev);
    p.setparams(BaudRate,8,NoParity,1);

    WriteLn ('Saving data to file.  Use the ESCAPE key to exit.');

    REPEAT
        IF KeyPressed THEN
            BEGIN
            Key := ReadKey;

            IF Key = EscapeKey THEN
                BEGIN
                Close (FileWrite);
                Exit;
                END;

            p.putchar(Key);
            END;

        IF p.CharReady THEN
            BEGIN
            RChar := p.ReadChar;
            BlockWrite (FileWrite, RChar, SizeOf (RChar), xResult);
            Write (RChar);
            END;

    UNTIL False;
    END;



PROCEDURE DisplayEditableLogString (LineData: Str80; Cursor: INTEGER);

VAR Inverse: BOOLEAN;
    Block:   INTEGER;

    BEGIN
    GoToXY (1, WhereY);

    WHILE Length (LineData) < 79 DO
        LineData := LineData + ' ';

    IF Length (LineData) > 79 THEN
        BEGIN
        LineData := Copy (LineData, 1, 78);
        LineData := LineData + '+';
        END;

    FOR Block := 1 TO 10 DO
        BEGIN
        Inverse := False;

        IF ActiveExchange = RSTNameAndQTHExchange THEN
            BEGIN
            CASE Block OF
                1: IF ((Cursor >= 1)  AND (Cursor <= 7))  THEN Inverse := True;
                2: IF ((Cursor >= 8)  AND (Cursor <= 17)) THEN Inverse := True;
                3: IF ((Cursor >= 18) AND (Cursor <= 23)) THEN Inverse := True;
                4: IF ((Cursor >= 24) AND (Cursor <= 29)) THEN Inverse := True;
                5: IF ((Cursor >= 30) AND (Cursor <= 41)) THEN Inverse := True;
                6: IF ((Cursor >= 45) AND (Cursor <= 47)) THEN Inverse := True;
                7: IF ((Cursor >= 50) AND (Cursor <= 52)) THEN Inverse := True;
                8: IF ((Cursor >= 54) AND (Cursor <= 77)) THEN Inverse := True;
                9: IF ((Cursor >= 77) AND (Cursor <= 78)) THEN Inverse := True;
                END;
            END
        ELSE
            CASE Block OF
                 1: IF ((Cursor >= 1)  AND (Cursor <= 7))  THEN Inverse := True;
                 2: IF ((Cursor >= 8)  AND (Cursor <= 17)) THEN Inverse := True;
                 3: IF ((Cursor >= 18) AND (Cursor <= 23)) THEN Inverse := True;
                 4: IF ((Cursor >= 24) AND (Cursor <= 29)) THEN Inverse := True;
                 5: IF ((Cursor >= 30) AND (Cursor <= 41)) THEN Inverse := True;
                 6: IF ((Cursor >= 42) AND (Cursor <= 43)) THEN Inverse := True;
                 7: IF ((Cursor >= 44) AND (Cursor <= 68)) THEN Inverse := True;
                 8: IF ((Cursor >= 69) AND (Cursor <= 76)) THEN Inverse := True;
                 9: IF ((Cursor >= 77) AND (Cursor <= 78)) THEN Inverse := True;
                END;

        IF Inverse THEN
            BEGIN
            TextColor (ActiveBackground);
            TextBackground (ActiveColor);
            END
        ELSE
            BEGIN
            TextColor (ActiveColor);
            TextBackground (ActiveBackground);
            END;

        IF ActiveExchange = RSTNameAndQTHExchange THEN
            BEGIN
            CASE Block OF
                1: Write (Copy (LineData,  1,  7));
                2: Write (Copy (LineData,  8, 10));
                3: Write (Copy (LineData, 18,  6));
                4: Write (Copy (LineData, 24,  6));
                5: Write (Copy (LineData, 30, 15));
                6: Write (Copy (LineData, 45,  5));
                7: Write (Copy (LineData, 50,  4));
                8: Write (Copy (LineData, 54, 23));
                9: Write (Copy (LineData, 77,  2));
                END;
            END
        ELSE
            BEGIN
            CASE Block OF
                1: Write (Copy (LineData,  1,  7));
                2: Write (Copy (LineData,  8, 10));
                3: Write (Copy (LineData, 18,  6));
                4: Write (Copy (LineData, 24,  6));
                5: Write (Copy (LineData, 30, 12));
                6: Write (Copy (LineData, 42,  2));
                7: Write (Copy (LineData, 44, 25));
                8: Write (Copy (LineData, 69,  8));
                9: Write (Copy (LineData, 77,  2));
               10: Write (Copy (LineData, 79,  1));
                END;
            END;
        END;

    IF Cursor < 80 THEN
        BEGIN
        GoToXY (Cursor, WhereY);
        TextColor (ActiveBackground);
        TextBackground (ActiveColor);
        END;
    END;



PROCEDURE EditWindowEditor (VAR EditLines: LogEntryArray;
                            CursorX: INTEGER; CursorY: INTEGER;
                            VAR DataChanged: BOOLEAN);

VAR CursorPosition, NewCursor, Line: INTEGER;
    PreviousCursorChar: CHAR;
    WindowString, TempString: Str160;
    KeyChar: CHAR;
    InsertMode: BOOLEAN;
    OriginalEditLines: LogEntryArray;
    TimeMark: TimeRecord;

    BEGIN
    DataChanged := False;
    OriginalEditLines := EditLines;
    InsertMode := False;

    IF NOT Doing2BSIQ THEN
        DisplayInsertMode (InsertMode);

    SaveAndSetActiveWindow (EditableLogWindow);
    GoToXY (CursorX, CursorY);

    WindowString := EditLines [CursorY];
    DisplayEditableLogString (WindowString, CursorX);

    REPEAT
        MarkTime (TimeMark);

        REPEAT
            IF NOT Doing2BSIQ THEN
                UpdateTimeAndRateDisplays (True, False);

            IF ElaspedSec100 (TimeMark) > 2000 THEN
                BEGIN
                EditLines [WhereY] := WindowString;
                DisplayEditableLogString (WindowString, 80);
                EditLines := OriginalEditLines;
                ClrScr;

                FOR Line := 1 TO 5 DO
                    BEGIN
                    GoToXY (1, Line);
                    DisplayEditableLogString (EditLines [Line], 80);
                    END;

                DataChanged := False;
                RestorePreviousWindow;
                Exit;
                END;
        UNTIL (KeyPressed);

        KeyChar := ReadKey;
        CursorPosition := WhereX;

        CASE KeyChar OF

          EscapeKey:
             BEGIN
             EditLines [WhereY] := WindowString;
             DisplayEditableLogString (WindowString, 80);

             IF DataChanged AND ConfirmEditChanges THEN
                 BEGIN
                 TempString := UpperCase (QuickEditResponse ('Save changes? (Y/N) : ', 1));

                 IF TempString [1] <> 'Y' THEN
                     BEGIN
                     EditLines := OriginalEditLines;
                     ClrScr;
                     FOR Line := 1 TO 5 DO
                         BEGIN
                         GoToXY (1, Line);
                         DisplayEditableLogString (EditLines [Line], 80);
                         END;
                     DataChanged := False;
                     END;
                 END;

             RestorePreviousWindow;
             Exit;
             END;



         TabKey:
             IF TabMode = NormalTabMode THEN
                 BEGIN
                 NewCursor := 8;
                 IF ActiveExchange = RSTNameAndQTHExchange THEN
                     BEGIN
                     IF CursorPosition >  7 THEN NewCursor := 18;
                     IF CursorPosition > 17 THEN NewCursor := 24;
                     IF CursorPosition > 23 THEN NewCursor := 30;
                     IF CursorPosition > 29 THEN NewCursor := 45;
                     IF CursorPosition > 44 THEN NewCursor := 50;
                     IF CursorPosition > 49 THEN NewCursor := 54;
                     IF CursorPosition > 53 THEN NewCursor := 77;
                     IF CursorPosition > 77 THEN
                         IF WhereY < NumberEditableLines THEN
                             BEGIN
                             EditLines [WhereY] := WindowString;
                             DisplayEditableLogString (WindowString, 80);
                             GoToXY (1, WhereY + 1);
                             WindowString := EditLines [WhereY];
                             NewCursor := 1;
                             END;
                     END
                 ELSE
                     BEGIN
                     IF CursorPosition >  7 THEN NewCursor := 18;
                     IF CursorPosition > 17 THEN NewCursor := 24;
                     IF CursorPosition > 23 THEN NewCursor := 30;
                     IF CursorPosition > 29 THEN NewCursor := 42;
                     IF CursorPosition > 41 THEN NewCursor := 44;
                     IF CursorPosition > 43 THEN NewCursor := 69;
                     IF CursorPosition > 68 THEN NewCursor := 77;
                     IF CursorPosition > 77 THEN
                         IF WhereY < NumberEditableLines THEN
                             BEGIN
                             EditLines [WhereY] := WindowString;
                             DisplayEditableLogString (WindowString, 80);
                             GoToXY (1, WhereY + 1);
                             WindowString := EditLines [WhereY];
                             NewCursor := 1;
                             END;
                     END;

                 DisplayEditableLogString (WindowString, NewCursor);
                 END
             ELSE
                 IF CursorPosition <= Length (WindowString) THEN
                     BEGIN
                     REPEAT
                         PreviousCursorChar := WindowString [CursorPosition];
                         Inc (CursorPosition);
                     UNTIL ((WindowString [CursorPosition] <> ' ') AND
                           (PreviousCursorChar = ' ')) OR (CursorPosition = Length (WindowString) + 1);
                     DisplayEditableLogString (WindowString, CursorPosition);
                     END
                 ELSE
                     IF WhereY < NumberEditableLines THEN
                         BEGIN
                         EditLines [WhereY] := WindowString;
                         DisplayEditableLogString (WindowString, 80);
                         GoToXY (1, WhereY + 1);
                         WindowString := EditLines [WhereY];
                         DisplayEditableLogString (WindowString, 1);
                         END;


         ControlA:
             IF CursorPosition > 1 THEN
                 BEGIN
                 REPEAT
                     Dec (CursorPosition);
                     PreviousCursorChar := WindowString [CursorPosition - 1];
                 UNTIL ((WindowString [CursorPosition] <> ' ') AND
                        (PreviousCursorChar = ' ')) OR (CursorPosition = 1);

                 DisplayEditableLogString (WindowString, CursorPosition);
                 END
             ELSE
                 IF WhereY > 1 THEN
                     BEGIN
                     EditLines [WhereY] := WindowString;
                     DisplayEditableLogString (WindowString, 80);
                     WindowString := EditLines [WhereY];
                     DisplayEditableLogString (WindowString, 79);
                     END;


            ControlC:
                BEGIN
                EditLines [WhereY] := WindowString;
                DisplayEditableLogString (WindowString, 80);
                WindowString := EditLines [NumberEditableLines];
                DisplayEditableLogString (WindowString, CursorPosition);
                END;

            ControlD:
                BEGIN
                IF CursorPosition <= Length (WindowString) THEN
                    Inc (CursorPosition);
                DisplayEditableLogString (WindowString, CursorPosition);
                END;

            ControlE, ControlW:
                IF WhereY > 1 THEN
                    BEGIN
                    EditLines [WhereY] := WindowString;
                    DisplayEditableLogString (WindowString, 80);
                    GoToXY (1, WhereY - 1);
                    WindowString := EditLines [WhereY];
                    DisplayEditableLogString (WindowString, CursorPosition);
                    END;

            ControlF:
                IF CursorPosition <= Length (WindowString) THEN
                    BEGIN
                    REPEAT
                        PreviousCursorChar := WindowString [CursorPosition];
                        Inc (CursorPosition);
                    UNTIL ((WindowString [CursorPosition] <> ' ') AND
                          (PreviousCursorChar = ' ')) OR (CursorPosition = Length (WindowString) + 1);
                    DisplayEditableLogString (WindowString, CursorPosition);
                    END
                ELSE
                    IF WhereY < NumberEditableLines THEN
                        BEGIN
                        EditLines [WhereY] := WindowString;
                        DisplayEditableLogString (WindowString, 80);
                        GoToXY (1, WhereY + 1);
                        WindowString := EditLines [WhereY];
                        DisplayEditableLogString (WindowString, 1);
                        END;

            ControlS:
                BEGIN
                IF CursorPosition > 1 THEN
                    Dec (CursorPosition);
                DisplayEditableLogString (WindowString, CursorPosition);
                END;

            ControlY:
                BEGIN
                WindowString := '                                                                            ';
                CursorPosition := 1;
                DisplayEditableLogString (WindowString, CursorPosition);
                DataChanged := True;
                END;

            ControlX, ControlZ:
                IF WhereY < NumberEditableLines THEN
                    BEGIN
                    EditLines [WhereY] := WindowString;
                    DisplayEditableLogString (WindowString, 80);
                    GoToXY (WhereX, WhereY + 1);
                    WindowString := EditLines [WhereY];
                    DisplayEditableLogString (WindowString, CursorPosition);
                    END;

            CarriageReturn:
                IF WhereY < NumberEditableLines THEN
                    BEGIN
                    EditLines [WhereY] := WindowString;
                    DisplayEditableLogString (WindowString, 80);
                    GoToXY (1, WhereY + 1);
                    WindowString := EditLines [WhereY];
                    DisplayEditableLogString (WindowString, 1);
                    END;

            BackSpace:
                IF CursorPosition > 1 THEN
                    BEGIN
                    Dec (CursorPosition);
                    WindowString [CursorPosition] := ' ';
                    DisplayEditableLogString (WindowString, CursorPosition);
                    END;

            NullCharacter:
                BEGIN
                KeyChar := ReadKey;

                CASE KeyChar OF
                    UpArrow:
                      IF WhereY > 1 THEN
                        BEGIN
                        EditLines [WhereY] := WindowString;
                        DisplayEditableLogString (WindowString, 80);
                        GoToXY (CursorPosition, WhereY - 1);
                        WindowString := EditLines [WhereY];
                        DisplayEditableLogString (WindowString, CursorPosition);
                        END;



                    DownArrow:
                      IF WhereY < NumberEditableLines THEN
                          BEGIN
                          EditLines [WhereY] := WindowString;
                          DisplayEditableLogString (WindowString, 80);
                          GoToXY (CursorPosition, WhereY + 1);
                          WindowString := EditLines [WhereY];
                          DisplayEditableLogString (WindowString, CursorPosition);
                          END
                      ELSE
                          BEGIN
                          EditLines [WhereY] := WindowString;
                          DisplayEditableLogString (WindowString, 80);

                          IF DataChanged AND ConfirmEditChanges THEN
                              BEGIN
                              TempString := UpperCase (QuickEditResponse ('Save changes? (Y/N) : ', 1));

                              IF TempString [1] <> 'Y' THEN
                                  BEGIN
                                  EditLines := OriginalEditLines;
                                  ClrScr;
                                  FOR Line := 1 TO 5 DO
                                      BEGIN
                                      GoToXY (1, Line);
                                      DisplayEditableLogString (EditLines [Line], 80);
                                      END;
                                  DataChanged := False;
                                  END;
                              END;

                          RestorePreviousWindow;
                          Exit;
                          END;


                    LeftArrow:
                      BEGIN
                      IF CursorPosition > 1 THEN
                          Dec (CursorPosition);
                      DisplayEditableLogString (WindowString, CursorPosition);
                      END;

                    RightArrow:
                      BEGIN
                      IF CursorPosition <= Length (WindowString) THEN
                          Inc (CursorPosition);
                      DisplayEditableLogString (WindowString, CursorPosition);
                      END;

                    HomeKey:
                      BEGIN
                      EditLines [WhereY] := WindowString;
                      DisplayEditableLogString (WindowString, 80);
                      GoToXY (1, 1);
                      WindowString := EditLines [1];
                      DisplayEditableLogString (WindowString, 1);
                      END;

                    EndKey:
                      BEGIN
                      EditLines [WhereY] := WindowString;
                      DisplayEditableLogString (WindowString, 80);
                      GoToXY (1, NumberEditableLines);
                      WindowString := EditLines [NumberEditableLines];
                      DisplayEditableLogString (WindowString, 1);
                      END;

                    ShiftTab:
                        IF TabMode = NormalTabMode THEN
                            BEGIN
                            NewCursor := 69;
                            IF CursorPosition < 77 THEN NewCursor := 44;
                            IF CursorPosition < 69 THEN NewCursor := 42;
                            IF CursorPosition < 44 THEN NewCursor := 30;
                            IF CursorPosition < 42 THEN NewCursor := 24;
                            IF CursorPosition < 30 THEN NewCursor := 18;
                            IF CursorPosition < 24 THEN NewCursor :=  8;
                            IF CursorPosition < 18 THEN NewCursor :=  1;
                            IF CursorPosition < 8  THEN
                                IF WhereY > 1 THEN
                                    BEGIN
                                    EditLines [WhereY] := WindowString;
                                    DisplayEditableLogString (WindowString, 80);
                                    GoToXY (1, WhereY - 1);
                                    WindowString := EditLines [WhereY];
                                    NewCursor := 77;
                                    END;
                            DisplayEditableLogString (WindowString, NewCursor);
                            END
                        ELSE
                            IF CursorPosition > 1 THEN
                                BEGIN
                                REPEAT
                                    Dec (CursorPosition);
                                    PreviousCursorChar := WindowString [CursorPosition - 1];
                                UNTIL ((WindowString [CursorPosition] <> ' ') AND
                                       (PreviousCursorChar = ' ')) OR (CursorPosition = 1);

                                DisplayEditableLogString (WindowString, CursorPosition);
                                END
                            ELSE
                                IF WhereY > 1 THEN
                                    BEGIN
                                    EditLines [WhereY] := WindowString;
                                    DisplayEditableLogString (WindowString, 80);
                                    WindowString := EditLines [WhereY];
                                    DisplayEditableLogString (WindowString, 79);
                                    END;


                    END;  { of case }
                END;   { of null string case }



            ELSE
              BEGIN
              IF KeyChar >= ' ' THEN
                  IF CursorPosition <= Length (WindowString) THEN
                      BEGIN
                      WindowString [CursorPosition] := KeyChar;
                      DisplayEditableLogString (WindowString, CursorPosition + 1);
                      DataChanged := True;
                      END
                  ELSE
                      IF CursorPosition < 79 THEN
                          BEGIN
                          WindowString := WindowString + KeyChar;
                          DisplayEditableLogString (WindowString, CursorPosition + 1);
                          DataChanged := True;
                          END;

              END;
            END;  { of case }

    UNTIL False;
    END;



PROCEDURE LoadPageBuffer (BufferNumber: INTEGER);

{ This procedure will load up the PageBuffer with one screen full of text
  from the file indicated by FileRead.  If the end of the file is found,
  the rest of the PageBuffer will be blank. }

VAR NumberLines: INTEGER;
    FileChar: CHAR;

    BEGIN
    TextBuffer [BufferNumber]^.NumberChars := 0;
    NumberLines := 0;

    WHILE NOT Eof (LogFileRead) DO
        BEGIN
        Read (LogFileRead, FileChar);

        IF FileChar = LineFeed THEN
            BEGIN
            Inc (NumberLines);
            IF NumberLines >= BigWindowRY - BigWindowLY + 1 THEN
                Exit;
            END;

        TextBuffer [BufferNumber]^.List [TextBuffer [BufferNumber]^.NumberChars] := FileChar;
        Inc (TextBuffer [BufferNumber]^.NumberChars);
        END;
    END;



PROCEDURE DisplayBuffer (BufferNumber: INTEGER);

VAR Address: INTEGER;

    BEGIN
    ClrScr;

    IF TextBuffer [BufferNumber]^.NumberChars > 0 THEN
        FOR Address := 0 TO TextBuffer [BufferNumber]^.NumberChars - 1 DO
           BEGIN
            IF TextBuffer [BufferNumber]^.List [Address] = ControlL THEN
               Write (' ')
            ELSE
               Write (TextBuffer [BufferNumber]^.List [Address]);
           END;

    DisplayedBuffer := BufferNumber;
    END;



PROCEDURE StartLogFileView (FileName: Str80);

    BEGIN
    IF MaxAvail < SizeOf (PageBuffer) THEN Exit;

    FirstBuffer     := 0;
    NumberBuffers   := 1;

    New (TextBuffer [FirstBuffer]);

    Assign (LogFileRead, FileName);
    Reset  (LogFileRead);

    LoadPageBuffer (FirstBuffer);
    DisplayBuffer  (FirstBuffer);

    IF (NOT Eof (LogFileRead)) AND (MaxAvail > SizeOf (PageBuffer)) THEN
        BEGIN
        New (TextBuffer [NumberBuffers]);
        LoadPageBuffer (NumberBuffers);
        Inc (NumberBuffers);
        END;
    END;



PROCEDURE LoadNextPage;

    BEGIN
    IF NOT Eof (LogFileRead) THEN               { there is more to load }
        BEGIN
        IF (MaxAvail > SizeOf (PageBuffer)) AND (NumberBuffers < MaxBuffers - 1) THEN  { there is more memory }
            BEGIN
            New (TextBuffer [NumberBuffers]);
            LoadPageBuffer (NumberBuffers);
            Inc (NumberBuffers);
            END
        ELSE                                    { no new buffers, wrap }
            BEGIN
            LoadPageBuffer (FirstBuffer);
            Inc (FirstBuffer);
            IF FirstBuffer = NumberBuffers THEN FirstBuffer := 0;
            END;
        END;
    END;



PROCEDURE ShowNextPage;

{ This procedure will display the next page and load the next page after
  that into the appropriate buffer.   }

    BEGIN
    IF NumberBuffers > 1 THEN                            { multiple buffers }
        BEGIN
        Inc (DisplayedBuffer);                           { is already loaded }

        IF DisplayedBuffer = NumberBuffers THEN          { need to wrap to 0 }
            DisplayedBuffer := 0;

        IF DisplayedBuffer <> FirstBuffer THEN
            DisplayBuffer (DisplayedBuffer)
        ELSE
            BEGIN
            Dec (DisplayedBuffer);
            IF DisplayedBuffer < 0 THEN DisplayedBuffer := NumberBuffers - 1;
            END;

        LoadNextPage;
        END
    ELSE                                    { we are using just one buffer }
        IF NOT Eof (LogFileRead) THEN
            BEGIN
            LoadPageBuffer (0);
            DisplayBuffer (0);
            END;
    END;



PROCEDURE ShowPreviousPage;

    BEGIN
    IF DisplayedBuffer <> FirstBuffer THEN
        BEGIN
        Dec (DisplayedBuffer);

        IF DisplayedBuffer < 0 THEN                  { need to wrap }
            DisplayedBuffer := NumberBuffers - 1;

        DisplayBuffer (DisplayedBuffer);
        END;
    END;



PROCEDURE ViewRadioDebug;

VAR Key: CHAR;
    FileString, FileName: STRING;
    FileRead: FILE;
    Lines, RecordNumber: INTEGER;
    Band: BandType;
    Mode: ModeType;
    Freq: LONGINT;
    RealFreq: REAL;

    BEGIN
    ClrScr;
    TextColor (Yellow);

    WriteLnCenter ('Look at Radio1Type.DBG file');
    WriteLn;

    TextColor (Cyan);

    WriteLn ('This procedure will allow you to look at a Radio1Type.DddBG file and have the');
    WriteLn ('program calculate the frequency and mode from that data using the same');
    WriteLn ('algorithm that the program would us if it was interfaced to that Radio1Type.');
    WriteLn;

    FileName := GetResponse ('Enter filename of Radio1Type debug file to process : ');
    IF FIleName = '' THEN Exit;

    IF NOT FileExists (FileName) THEN
        BEGIN
        ReportError ('Unable to find ' + FileName);
        Exit;
        END;

    REPEAT
        Key := UpCase (GetKey ('Enter Radio1Type type: (K)enwood or (I)com: '));
        IF Key = EscapeKey THEN Exit;
    UNTIL (Key = 'K') OR (Key = 'I');
    WriteLn;

    CASE Key OF
        'K': Radio1Type := TS850; {KK1L: 6.73 NOTE This covers the K2 case as well!}

        'I': Radio1Type := IC781; {KK1L: 6.73 Was IC735. This rig uses the wrong freq data length}

        END;

    Assign  (FileRead, FileName);
    Reset   (FileRead, 1);

    RecordNumber := 1;
    Lines := 7;

    TextColor (Cyan);

    WHILE NOT Eof (FileRead) DO
        BEGIN
        BlockRead (FileRead, FileString, SizeOf (FileString));

        IF GetRadioParameters (RadioOne, FileString, Freq, Band, Mode, TRUE, False) THEN
            BEGIN
            RealFreq := Freq / 1000;
            WriteLn ('Record #', RecordNumber, ' ', RealFreq:8:3, ' kHz  ', BandString [Band], ModeString [Mode]);
            END
        ELSE
            WriteLn ('Error found at record ', RecordNumber);

        Inc (RecordNumber);
        Inc (Lines);

        IF (Lines >= 22) AND NOT Eof (FileRead) THEN
            BEGIN
            WaitForKeyPressed;
            Lines := 1;
            TextColor (Cyan);
            ClrScr;
            END;

        END;

    Close (FileRead);
    END;



PROCEDURE ViewLogFile;

VAR Buffer: INTEGER;
    Key: CHAR;
    TempString: Str20;
    TimeMark: TimeRecord;
    FileName: Str80;

    BEGIN
    IF QTCsEnabled THEN
        BEGIN

        REPEAT
            TempString := UpperCase (QuickEditResponse ('(Q)TC file or (L)og file view? (Q/L) : ', 1));
            IF TempString = EscapeKey THEN Exit;
            Key := TempString [1];
        UNTIL (Key = 'Q') OR (Key = 'L');

        IF Key = 'Q' THEN
            FileName := QTCFileName
        ELSE
            FileName := LogFileName;
        END
    ELSE
        FileName := LogFileName;

    QuickDisplay ('File view.  Use PageUp/Down, HOME and END.  ESCAPE to quit');

    SaveAndSetActiveWindow (BigWindow);
    StartLogFileView (FileName);
    DisplayFreeMemory;

    IF Key = 'Q' THEN { Go to end of file as starting point }
        BEGIN
        ClrScr;
        Write ('Reading file...  Use ESCAPE to stop.');

        WHILE (NOT Eof (LogFileRead)) AND (NOT KeyPressed) DO
            LoadNextPage;

        IF KeyPressed THEN
            WHILE KeyPressed DO Key := ReadKey;

        DisplayedBuffer := FirstBuffer - 1;
        IF DisplayedBuffer < 0 THEN
            DisplayedBuffer := NumberBuffers - 1;
        DisplayBuffer (DisplayedBuffer);
        END;

    MarkTime (TimeMark);

    REPEAT
        WHILE KeyPressed DO ReadKey;

        REPEAT
            UpdateTimeAndRateDisplays (False, False);

        IF (ActiveMultiPort <> nil) OR (MultiUDPPort > -1) THEN
            IF ElaspedSec100 (TimeMark) > 2000 THEN
                BEGIN
                RestorePreviousWindow;
                RemoveWindow (QuickCommandWindow);
                Close (LogFileRead);

                FOR Buffer := 0 TO NumberBuffers - 1 DO
                    Dispose (TextBuffer [Buffer]);
                DisplayFreeMemory;
                Exit;
                END;

        millisleep;
        UNTIL KeyPressed;

        Key := ReadKey;

        MarkTime (TimeMark);

        CASE Key OF
            NullKey:
                BEGIN
                Key := ReadKey;

                CASE Key OF
                    PageUpKey:   ShowPreviousPage;

                    PageDownKey: ShowNextPage;

                    HomeKey:
                        BEGIN
                        IF MaxAvail > SizeOf (PageBuffer) THEN
                            DisplayBuffer (0)
                        ELSE
                            BEGIN
                            Close (LogFileRead);
                            FOR Buffer := 0 TO NumberBuffers - 1 DO
                                Dispose (TextBuffer [Buffer]);
                            StartLogFileView (FileName);
                            END;
                        END;

                    EndKey:
                        BEGIN
                        ClrScr;
                        Write ('Reading file...  Use ESCAPE to stop.');

                        WHILE (NOT Eof (LogFileRead)) AND (NOT KeyPressed) DO
                            LoadNextPage;

                        IF KeyPressed THEN
                            WHILE KeyPressed DO Key := ReadKey;

                        DisplayedBuffer := FirstBuffer - 1;
                        IF DisplayedBuffer < 0 THEN
                            DisplayedBuffer := NumberBuffers - 1;
                        DisplayBuffer (DisplayedBuffer);
                        END;

                    END;
                END;

            EscapeKey:
                BEGIN
                RestorePreviousWindow;
                RemoveWindow (QuickCommandWindow);
                Close (LogFileRead);

                FOR Buffer := 0 TO NumberBuffers - 1 DO
                    Dispose (TextBuffer [Buffer]);
                DisplayFreeMemory;
                Exit;
                END;

            END;

    DisplayFreeMemory;
    UNTIL False;
    END;



PROCEDURE SetAlarm;

VAR TempString, HourTempString, MinuteTempString: Str80;
    CharPointer: INTEGER;

    BEGIN
    IF AlarmSet THEN
        BEGIN
        RemoveWindow (AlarmWindow);
        AlarmSet := False;
        Exit;
        END;

    SaveSetAndClearActiveWindow (QuickCommandWindow);

    REPEAT
        ClrScr;

        TempString := LineInput ('Enter alarm time (HH:MM) : ', '', False, False);

        IF (TempString = '') OR (TempString = EscapeKey) THEN
            BEGIN
            RemoveAndRestorePreviousWindow;
            Exit;
            END;

    UNTIL TempString [3] = ':';

    HourTempString := '';

    CharPointer := 1;

    WHILE TempString [CharPointer] <> ':' DO
        BEGIN
        HourTempString [CharPointer] := TempString [CharPointer];
        Inc (CharPointer);
        END;

    HourTempString [0] := Chr (CharPointer - 1);

    Inc (CharPointer);

    MinuteTempString [1] := TempString [CharPointer];
    Inc (CharPointer);
    MinuteTempString [2] := TempString [CharPointer];
    MinuteTempString [0] := Chr (2);

    Val (HourTempString, AlarmHour);
    Val (MinuteTempString, AlarmMinute);

    RemoveAndRestorePreviousWindow;
    SaveSetAndClearActiveWindow (AlarmWindow);

    Write (' Alarm = ', HourTempString, ':', MinuteTempString);
    AlarmSet := True;
    RestorePreviousWindow;
    END;



PROCEDURE ContextHelp (Subject: HelpSubject);

VAR Key: CHAR;

    BEGIN
    RemoveWindow (EditableLogWindow);
    RemoveWindow (TotalWindow);

    SaveSetAndClearActiveWindow (BigWindow);
    ClrScr;
    WriteLnCenter ('HELP MENU');
    WriteLn;

    CASE Subject OF
        NoSubject:
            BEGIN
            END;
        END;

    WriteLn;
    Write ('Press any key to continue...');
    RestorePreviousWindow;

    REPEAT
        UpdateTimeAndRateDisplays (False, False)
    UNTIL KeyPressed;

    Key := ReadKey;
    IF Key = NullKey THEN Key := ReadKey;
    END;



PROCEDURE ProcessAltHelp;

    BEGIN
    CASE ReadKey OF
        AltDash:
             BEGIN
             WriteLn ('The Alt-- (Alt Dash) command will toggle the Auto Send feature if the AUTO');
             WriteLn ('SEND CHARACTER COUNT has been set to something greater than zero.  When ');
             WriteLn ('enabled, an arrow will appear above the call window showing you the cursor');
             WriteLn ('position where CW will be automatically started when entering a callsign.');
             WriteLn ('When the Auto Send feature is disabled, this arrow will disappear.');
             END;

        AltEqual:
             BEGIN
             WriteLn ('The Alt-= does two different things depending on the active mode.');
             WriteLn;
             WriteLn ('If you are in the CW mode, this command will toggle the sidetone on or off.');
             WriteLn ('If the sidetone was set to zero in LOGCFG.DAT, it will be turned on at 700');
             WriteLn ('hertz.');
             WriteLn;
             WriteLn ('If you are in the SSB mode and the DVP is enabled, you will be shown a list');
             WriteLn ('of the backcopy files you have made and can review or delete them.');
             END;

        AltA:
             BEGIN
             WriteLn ('The Alt-A has two functions.  If you have entered some characters in the call');
             WriteLn ('window and have specified a SCP FILENAME (e.g. MASTER.DTA) then a manual super');
             WriteLn ('check partial will be performmed.  Otherwise, this command will allow you to');
             WriteLn ('control a built in alarm clock.');
             WriteLn;
             WriteLn ('When setting the alarm, you will be asked to enter the time you want the alarm');
             WriteLn ('sound.  This time will be displayed in the lower right corner of the screen.');
             WriteLn ('To stop or clear the alarm, press Alt-A again.  It will signal you every few');
             WriteLn ('minutes until you turn it off.');
             WriteLn;
             WriteLn ('When performming a super check partial, the results are shown in the editable');
             WriteLn ('log window.  Press Alt-A again to clear the results.  A minimum of 2 characters');
             WriteLn ('need to be entered and you can use question marks to match any character.');
             END;

        AltB:
             BEGIN
             WriteLn ('The Alt-B command will move you up one band.  If the MULTIPLE BANDS flag');
             WriteLn ('has been set to FALSE (as it would automatically in a single band');
             WriteLn ('contest), and you have made at least one QSO, nothing will happen.');
             END;

        AltC:
             BEGIN
             WriteLn ('The Alt-C command will continue the last auto CQ that was set up using the');
             WriteLn ('Alt-Q command.  Remember the PageUp and PageDown keys are redefined while ');
             WriteLn ('you are auto CQing.  Pressing them will change the delay time between CQs.');
             END;

        AltD:
             BEGIN
             WriteLn ('The Alt-D command will perform a dupecheck on the inactive radio''s band and');
             WriteLn ('mode.  You will be asked for the callsign of the station you want to have');
             WriteLn ('checked.  The QSO and multiplier status windows will be updated with the');
             WriteLn ('information for that station.  If you decide to work the station, pressing');
             WriteLn ('the space bar will put you in the Search and Pounce mode with the proper');
             WriteLn ('band and mode set.  After the QSO is complete, you will be returned to the');
             WriteLn ('CQ mode with your original band and mode set.');
             WriteLn;
             WriteLn ('This command is even more powerful if you are using the TWO RADIO MODE on CW.');
             WriteLn ('In this case, pressing the space bar will also call the station as if you');
             WriteLn ('pressed F1, wait for the CW to stop, and then call CQ on the original radio.');
             WriteLn ('Pressing F2 or RETURN will interrupt this CQ and send the exchange on the');
             WriteLn ('second radio.  Finally a CQ will start back on the first radio automatically.');
             END;

        AltE:
             BEGIN
             WriteLn ('The Alt-E command will allow you to edit the editable log which contains the');
             WriteLn ('last five QSOs you have made.  The TAB and Shift-TAB keys can be used to move');
             WriteLn ('the highlighted cursor field forward or backward.  This is a low level edit,');
             WriteLn ('so if you make changes to the QTH, you need to make the changes to the');
             WriteLn ('multiplier field.  This editor will only allow you to overwrite data so the');
             WriteLn ('other columns will not be misaligned by adding characters.');
             WriteLn;
             WriteLn ('When you are done editing the log, press ESCAPE.  You will then be asked if you');
             WriteLn ('want to save the changes you have made, or go back to what you had before');
             WriteLn ('executing the Alt-E command.  CONFIRM EDIT CHANGES can be set FALSE to disable');
             WriteLn ('being asked if you want to save the changes.');
             WriteLn;
             WriteLn ('You can also activate the editor if your cursor is in a blank call window by');
             WriteLn ('pressing the up arrow.');
             END;

        AltF:
             BEGIN
             WriteLn ('The Alt-F command will force a save of the LOG.DAT file to the floppy that');
             WriteLn ('was set up with a FLOPPY FILE SAVE NAME command in LOGCFG.DAT.  If the name');
             WriteLn ('was not set up, no save will be done.  You can make these saves happen auto-');
             WriteLn ('matically by using the FLOPPY FILE SAVE FREQUENCY command in LOGCFG.DAT');
             END;

        AltG:
             BEGIN
             WriteLn ('If there is more than one type of remaining multiplier display, the Alt-G');
             WriteLn ('command will switch between them.  For example, in the CQ WW contest, the');
             WriteLn ('Alt-G command will switch between the remaining country display and the');
             WriteLn ('remaining zone list.  Please note that there is not a remaining prefix list.');
             END;

        AltH:
             BEGIN
             WriteLn ('The Alt-H command enters the online help function that you are now using.');
             END;

        AltI:
             BEGIN
             WriteLn ('The Alt-I command will increment a (received) numeric value in the exchange');
             WriteLn ('window by one.  This is handy when you are searching and pouncing and didn''t');
             WriteLn ('bust through the pileup.');
             END;

        AltJ:
             BEGIN
             WriteLn ('The Alt-J command will toggle the enable for a multiplier bell.  You can tell');
             WriteLn ('it is enabled when the bell rings when pressing Alt-J.');
             END;

        AltK:
             BEGIN
             WriteLn ('The Alt-K command will disable the sending of CW immediately. Sending will be');
             WriteLn ('restored when either another Alt-K command is issued, or when a CW function');
             WriteLn ('key memory is pressed.  While sending is disabled, the code speed window will');
             WriteLn ('show NO CW!!.  This mode is very handy when having to take over a QSO by');
             WriteLn ('sending manually.');
             WriteLn;
             WriteLn ('If you are using the DVP, the Alt-K command will enable or disable DVP sending.');
             END;

        AltL:
             BEGIN
             WriteLn ('The Alt-L command will allow you to look through your LOG.DAT file for all');
             WriteLn ('occurances of a search string.  This can be used to find a previous QSO and');
             WriteLn ('prove to someone that they really are a dupe.  If you are looking for N6AR,');
             WriteLn ('it will help to put a space after the N6AR so you won''t also get entries ');
             WriteLn ('that start with N6AR (ie: N6ARA).  The question mark will match any character.');
             WriteLn ('Searches are case insensitive.  It can be used anywhere except as the first');
             WriteLn ('character of the search string.  If there is something in the call window,');
             WriteLn ('it will be used as a default which you can simply type over if you don''t want');
             WriteLn ('to use it.');
             END;

        AltM:
             BEGIN
             WriteLn ('The Alt-M command will swap modes between CW and SSB.  If the MULTIPLE MODES');
             WriteLn ('ENABLED flag has been set to FALSE (as it would in a single mode contest),');
             WriteLn ('and you have made at least one QSO, nothing will happen.');
             END;

        AltN:
             BEGIN
             WriteLn ('The Alt-N command will put your Kenwood or Yaesu radio into split mode and');
             WriteLn ('set the transmit VFO to the frequency entered.  You can enter just the last');
             WriteLn ('three digits of the frequency in most cases.  You can also activate this');
             WriteLn ('function with the single dash key, allowing you to enter the frequency by');
             WriteLn ('using only the numeric keypad (in NUM LOCK mode).');
             END;

        AltO:
             BEGIN
             WriteLn ('The Alt-O command allows you to add reminders on line without having to stop');
             WriteLn ('the program and edit the LOGCFG.DAT file.  Added reminders will automatically');
             WriteLn ('be written to the LOGCFG.DAT file so they will be remembered in the case of');
             WriteLn ('a power failure.  Control characters can be entered by pressing control-P and');
             WriteLn ('then the control character.');
             END;

        AltP:
             BEGIN
             WriteLn ('The Alt-P command will allow you to change the contents of a function key');
             WriteLn ('memory or other QSO message.  Keep in mind that there are two sets of function');
             WriteLn ('key memories, those for CQ mode and those for the exchange/search and pounce');
             WriteLn ('mode.  Follow the prompts to edit other messages such as CQ Exchange.  In all');
             WriteLn ('cases, you will be shown the existing message which you can either edit or');
             WriteLn ('overwrite.  ESCAPE will exit you from the AltP function with no changes made');
             WriteLn ('to the message.  Your new message will be appended to your LOGCFG.DAT file so');
             WriteLn ('it will be there if you restart the program.');
             END;

        AltQ:
             BEGIN
             WriteLn ('The Alt-Q command will allow you to set up a given memory to be repeated at');
             WriteLn ('selected intervals.  This is handy for making a CQ repeat automatically.');
             WriteLn ('When any key is pressed, the CQ will stop immediately.  If the key is a valid');
             WriteLn ('callsign key, it will be entered into the call window.  To resume the last');
             WriteLn ('auto CQ setup, use the Alt-C command.  While you are auto CQing, you can ');
             WriteLn ('use the PageUp and PageDown keys to change the delay time between messages');
             WriteLn ('in half second steps.');
             END;

        AltR:
             BEGIN
             WriteLn ('The Alt-R command will toggle between the two radios you have set up.');
             WriteLn ('The mode and band will be updated to the proper values and the radio name');
             WriteLn ('display in the lower left corner of the screen will be updated.');
             WriteLn;
             WriteLn ('If you are on CW mode, the code speed will be remembered for each radio');
             WriteLn ('separately.');
             END;

        AltS:
             BEGIN
             WriteLn ('The Alt-S command will allow you to enter the desired code speed.  If you');
             WriteLn ('want to use the speed knob on the MM3, enter 0 WPM.  You can also change');
             WriteLn ('the code speed by using the PageUp and PageDown keys.');
             WriteLn;
             WriteLn ('If you are using two radios, the code speed is set separately for each');
             WriteLn ('radio.');
             END;

        AltT:
             BEGIN
             WriteLn ('The Alt-T command will allow you to set the time and date.  The time will');
             WriteLn ('be set with the seconds at zero.');
             WriteLn;
             WriteLn ('If you are using the multi network, you will be asked if you would like to');
             WriteLn ('send the date and time to all of the computers on the network.');
             END;

        AltU:
             BEGIN
             WriteLn ('The Alt-U command will move the contents of the editable log into the LOG.DAT');
             WriteLn ('file.  This is normally done after the contest is over so all your contacts are');
             WriteLn ('in the LOG.DAT file.  The LOG.TMP file will be erased.  This command is also');
             WriteLn ('useful when QTCs are enabled as the contacts in the editable log window must');
             WriteLn ('be moved into the LOG.DAT file before they can be sent as QTCs.');
             END;

        AltV:
             BEGIN
             WriteLn ('The Alt-V command will move you down one band.  If the MULTIPLE BANDS ENABLED');
             WriteLn ('has been set to FALSE (as it would for a single band contest), nothing will');
             WriteLn ('happen.');
             END;

        AltW:
             BEGIN
             WriteLn ('The Alt-W command will allow you to reset the wake up counter to zero.');
             WriteLn ('You would do this when the wake up timeout alarm has sounded and you want');
             WriteLn ('it to stop as if you had made another QSO.');
             END;

        AltX:
             BEGIN
             WriteLn ('The Alt-X command will allow you to exit the program.  You will be asked if');
             WriteLn ('you really want to exit in case you hit Alt-X by mistake.');
             END;

        AltY:
             BEGIN
             WriteLn ('The Alt-Y command will delete the last QSO you have made that is displayed');
             WriteLn ('on the bottom of the editable log window.  This contact can be restored');
             WriteLn ('by pressing Alt-Y again before another contact is made.');
             END;

        AltZ:
             BEGIN
             WriteLn ('The Alt-Z command will recalculate the initial exchange entry based upon');
             WriteLn ('the callsign entered in the call window.  This is handy if you came back');
             WriteLn ('to a station, then change his prefix, and want to have the program to tell');
             WriteLn ('you his zone.');
             END;

        Alt1:
             BEGIN
             WriteLn ('Pressing Alt and a number key (ie: Alt-1) will increment the time to the');
             WriteLn ('next even minute.  This function is quite handy if you are entering QSOs');
             WriteLn ('manually from another log.  You would set the time and date to the first');
             WriteLn ('QSO of the log and then use this function to increment the time as needed');
             WriteLn ('for each QSO.  This feature must be enabled by putting the following ');
             WriteLn ('command in your LOGCFG.DAT file: INCREMENT TIME ENABLE = TRUE.');
             WriteLn;
             WriteLn ('This function should not be used if you have set the HOUR OFFSET to a non');
             WriteLn ('zero value as it will affect your system clock.');
             END;

        END;

    END;




PROCEDURE PutUpHelpMenu (UpdateTimeAndRate: BOOLEAN);

VAR Key: CHAR;

  BEGIN
  RemoveWindow (EditableLogWindow);
  RemoveWindow (TotalWindow);

  REPEAT
    SaveSetAndClearActiveWindow (BigWindow);
    ClrScr;
    WriteLn ('Alt-A - Alarm set      Alt-P - Pgrm CW mem       Ctrl-B - Talk to packet TNC');
    WriteLn ('Alt-B - Band up        Alt-Q - Auto CQ setup     Ctrl-J - LOGCFG value edit');
    WriteLn ('Alt-C - Auto CQ resume Alt-R - Radio toggle      Ctrl-K - Clear dupesheet');
    WriteLn ('Alt-D - Dupecheck      Alt-S - Set CW speed      Ctrl-L - LOG.DAT file view');
    WriteLn ('Alt-E - Edit QSOs      Alt-T - Time/date set     Ctrl-N - Note entry into log');
    WriteLn ('Alt-F - Floppy save    Alt-U - Flush edit log    Ctrl-O - Missing mult report');
    WriteLn ('Alt-G - Swap mults     Alt-V - Band down         Ctrl-P - Possible call redo');
    WriteLn ('Alt-H - Help menu      Alt-W - Wake up reset     Ctrl-Q - QTC functions');
    WriteLn ('Alt-I - Inc rcvd #     Alt-X - Exit program      Ctrl-R - Last erased call');
    WriteLn ('Alt-J - Mult bell      Alt-Y - Delete last QSO   Ctrl-U - Last 10 packet spots');
    WriteLn ('Alt-K - Kill CW        Alt-Z - Redo initial ex   Ctrl-V - Execute config file');
    WriteLn ('Alt-L - Log search     Alt-= - CW tone/Backcopy  Ctrl-Y - Retime band map call');
    WriteLn ('Alt-M - SSB/CW Mode    Alt-- - AutoSend toggle   Ctrl-- - 2 radio dualing CQs');
    WriteLn ('Alt-N - XMIT freq      Alt-1 - Increment time    Ctrl-Ent Same as RET w/o msg');
    WriteLn ('Alt-O - Add reminder   " - Send multi message    ` - Send spot to packet.');
    WriteLn ('SPACE BAR - Check if dupe or if no call, go into S&P and send call');
    Write ('      Press the key you want more information for or ESCAPE to exit help:');
    RestorePreviousWindow;

    REPEAT
        begin
        IF UpdateTimeAndRate THEN
            UpdateTimeAndRateDisplays (False, False);
        millisleep;
        end;
    UNTIL KeyPressed;

    SaveSetAndClearActiveWindow (BigWindow);
    ClrScr;

    Key := ReadKey;

    CASE UpCase (Key) OF

        EscapeKey: Exit;
        NullKey: ProcessAltHelp;

        ' ':
            BEGIN
            WriteLn ('The most common use for the SPACE BAR is to check if a callsign entered');
            WriteLn ('in the call window is a dupe or not.  This is not a necessary step in ');
            WriteLn ('normal operation because the program does check the call itself when you');
            WriteLn ('press RETURN, but if you are interested in finding out it is a dupe before');
            WriteLn ('pressing RETURN (and possibly sending CW), then the SPACE BAR is an easy');
            WriteLn ('way to do this.  You will also be shown the station''s name, if known.');
            WriteLn;
            WriteLn ('If the call window is empty and there is not any dupe information on the');
            WriteLn ('screen in the upper right corner, then pressing SPACE BAR is a short cut way');
            WriteLn ('to enter the search and pounce mode AND send your callsign.');
            WriteLn;
            WriteLn ('When you use the Alt-D command to check for a dupe on the inactive radio');
            WriteLn ('or a packet spot comes up, there will be station information shown in the');
            WriteLn ('upper right hand corner of the screen.  If this information is present, ');
            WriteLn ('pressing the SPACE BAR will allow you to work that station.');
            END;

        '"':
            BEGIN
            WriteLn ('If you are using the program in the multi mode, you can send messages to ');
            WriteLn ('the other computers connected.  Use the " key to open a window and enter');
            WriteLn ('who you want the message to go to, a spaceq, and then the message.  You');
            WriteLn ('can address a message to the band you want the message to go to (160, 80');
            WriteLn ('75, 40, 20, 15 or 10) or to ALL of the computers.  The message will be');
            WriteLn ('instantly displayed on the proper computers with an audiable alert.');
            END;

        '`':
            BEGIN
            WriteLn ('The ` key will send a spot to packet when a valid call is in the call');
            WriteLn ('window, you have the packet port set up and the program can read the');
            WriteLn ('the frequency from your interfaced radio.');
            END;

        ControlB:
            BEGIN
            WriteLn ('The Control-B command allows you to access a 13 line window for talking to ');
            WriteLn ('packet TNC.  Typically you would access this window to log onto a packet');
            WriteLn ('cluster and then exit from it to operate a contest.  DX Spots that are new');
            WriteLn ('multipliers will be shown to you.  You can also type sh/dx while the packet');
            WriteLn ('window is up and then exit before the data shows up, and the spot information');
            WriteLn ('will be loaded into the spot memory that you can access with the Control-U');
            WriteLn ('command.');
            WriteLn;
            WriteLn ('While the packet window is active, you can press F1 to call CQ.  This is');
            WriteLn ('handy if you are talking to a friend on packet and want to continue to  call');
            WriteLn ('CQ in the contest.  If someone answers you, press ESCAPE to exit the window');
            WriteLn ('and then work the station.  When you press Control-B after the QSO, the window');
            WriteLn ('will show any data that you missed while you were busy.');
            WriteLn;
            WriteLn ('You need the PACKET PORT command in LOGCFG.DAT to enable packet operations.');
            END;

        ControlJ:
            BEGIN
            WriteLn ('The Control-J command can be used to change many of the LOGCFG.DAT commands');
            WriteLn ('while the program is running.  To see which ones can be accessed, simply try');
            WriteLn ('running the command.');
            WriteLn;
            WriteLn ('You can select which parameter you want to modify using the cursor keys.  For');
            WriteLn ('each entry, you are shown the LOGCFG.DAT name for the parameter, the current');
            WriteLn ('value of the parameter, and a short description explaining what the result of');
            WriteLn ('the current value is.  You can change the value by pressing RETURN.  For most');
            WriteLn ('of the parameters, this will toggle the value to the next value.  For others,');
            WriteLn ('you will have to enter a new value for the parameter.');
            WriteLn;
            WriteLn ('The Alt-W command may be used to write the selected entry to the LOGCFG.DAT ');
            WriteLn ('file.  This will make the change permanent even if the program is restarted.');
            END;

        ControlK:
            BEGIN
            WriteLn ('The Control-K command will clear the dupesheet.  This is used for those');
            WriteLn ('contests where you can work people again on the second day of the contest');
            WriteLn ('Use this command after the first day so you can work people again without');
            WriteLn ('the program flagging them as dupes.');
            END;

        ControlL:
            BEGIN
            WriteLn ('The Control-L command will allow you to browse through the LOG.DAT file.');
            WriteLn ('The PageUp, PageDown, Home and End keys can be used to move around. ');
            WriteLn ('No editing of the LOG.DAT is supported.  To exit, simply press ESCAPE.');
            END;

        ControlN:
            BEGIN
            WriteLn ('The Control-N command will allow you to input a single line note to the log.');
            WriteLn ('The note will appear with a semi-colon in front of it which makes sure the ');
            WriteLn ('line is not counted as a QSO.  After the contest, POST can create a file with');
            WriteLn ('all the notes you have made.  Any notes in your log will not appear in your');
            WriteLn ('final band/mode log as generated by POST.');
            WriteLn;
            END;

        ControlO:
            BEGIN
            WriteLn ('The Control-O command can be used when you have any kind of country DX     ');
            WriteLn ('multiplier.  This command will display a list of countries that you have   ');
            WriteLn ('worked on at least 4 bands, but not all 6 bands.  It will show you the bands');
            WriteLn ('with QSOs indicated with asterisks.  This display is quite useful to make ');
            WriteLn ('sure you are not missing any of the active countries on easy bands.');
            END;

        ControlP:
            BEGIN
            WriteLn ('The Control-P command will show you all the information known for the call');
            WriteLn ('presently in the call window, including possible calls (if enabled).');
            END;

        ControlQ:
            BEGIN
            WriteLn ('When using QTCs, the Control-Q command is used to either send or receive QTCs');
            WriteLn ('with the station you are currently working.');
            END;

        ControlR:
            BEGIN
            WriteLn ('If you have erased a callsign using the ESCAPE key, you can recall the ');
            WriteLn ('callsign with the Control-R command.  This can also be used for erased');
            WriteLn ('exchanges.');
            END;

        ControlU:
            BEGIN
            WriteLn ('The Control-U command allows you to review the last 10 packet spots.  The');
            WriteLn ('spots were either shown to you as new multipliers or they can come from');
            WriteLn ('a sh/dx command that was executed using the packet window (Control-B).  To');
            WriteLn ('load the spot memory using a sh/dx command, you must exit the packet window');
            WriteLn ('before the data comes back from the cluster.');
            WriteLn;
            WriteLn ('You can move a cursor to any of the listed stations and press RETURN to set');
            WriteLn ('up the program and your radio to work that station.');
            END;

        ControlY:
            BEGIN
            WriteLn ('When using the band map, the Control-Y command will refresh the time for');
            WriteLn ('whatever entry is currently blinking.');
            END;

        ControlDash:
            BEGIN
            WriteLn ('If you are using two radios, the Control-Dash function will send the      ');
            WriteLn ('message programmed in CQ memory Alt-F1 alternately on each radio.  This   ');
            WriteLn ('is typically a short CQ message so you can CQ on two bands at once.  If   ');
            WriteLn ('you get a response, simply type in the call as you normally would.  The CQ');
            WriteLn ('on the other band will finish and then the station will be called on the  ');
            WriteLn ('correct band.  While the station is sending you the exchange, another CQ  ');
            WriteLn ('will be sent on the other band.  This technique allows you to be          ');
            WriteLn ('transmitting 100 percent of the time!  It is best used when the rate is ');
            WriteLn ('fairly slow on both bands (ie: around 40 per hour or less) and with short ');
            WriteLn ('CQ messages (e.g. TEST N6TR TEST).');
            END;

        ControlBackSlash:
            BEGIN
            WriteLn ('The Control-\ or Control-Enter key will allow you to take a CQ mode QSO to ');
            WriteLn ('the next step without sending CW.  This applies to either the CQ EXCHANGE or');
            WriteLn ('the QSL MESSAGE.');
            END;

        ELSE
            BEGIN
            ClrScr;
            WriteLn;
            WriteLn ('No help available for that command');
            Tone.DoABeep (Single);
            END;
        END;

    WriteLn;
    Write ('Press any key to continue...');
    RestorePreviousWindow;

    REPEAT
        IF UpdateTimeAndRate THEN
            UpdateTimeAndRateDisplays (False, False);
        millisleep;
    UNTIL KeyPressed;

    IF ReadKey = NullKey THEN ReadKey;
  UNTIL False;
  END;




PROCEDURE DisplayCountryInformation (FileName: Str80; Call: CallString);

{ This procedure will go search through the file specified and if it
  finds an entry with the country ID for the callsign indicated, it
  will display the data contained after that line, until the next blank
  line if found (up to five lines).  The information will be displayed
  in the editable log window. }

VAR FileRead: TEXT;
    CountryID: Str20;
    FileString: Str80;

    BEGIN
    IF NOT OpenFileForRead (FileRead, FileName) THEN Exit;

    CountryID := CountryTable.GetCountryID (CountryTable.GetCountry (Call, True));
    CountryID := UpperCase (CountryID);

    WHILE NOT Eof (FileRead) DO
        BEGIN
        ReadLn (FileRead, FileString);

        IF UpperCase (FileString) = CountryID THEN
            BEGIN
            SaveSetAndClearActiveWindow (EditableLogWindow);

            REPEAT
                ReadLn (FileRead, FileString);

                IF FileString <> '' THEN
                    BEGIN
                    IF WhereX > 1 THEN WriteLn;
                    Write (FileString);
                    END;

            UNTIL (WhereY = 5) OR (FileString = '');

            Close (FileRead);
            RestorePreviousWindow;
            Exit;
            END;
        END;

    Close (FileRead);
    END;



PROCEDURE ComputeGridDistance;

VAR Grid1, Grid2: Str20;
    Distance: REAL;

    BEGIN
    ClrScr;
    TextColor (Yellow);
    WriteLnCenter ('COMPUTE DISTANCE BETWEEN TWO GRID SQUARES');
    TextColor (Cyan);
    WriteLn;
    WriteLn ('This routine will compute the distance between two grid squares in kilometers.');
    WriteLn;

    REPEAT
        Grid1 := UpperCase (GetResponse ('Enter first grid (none to exit) : '));
        IF Grid1 = '' THEN Exit;
        Grid2 := UpperCase (GetResponse ('Enter second grid (none to exit) : '));
        IF Grid2 = '' THEN Exit;

        Distance := GetDistanceBetweenGrids (Grid1, Grid2);
        WriteLn ('Distance = ', Distance:6:1, ' kilometers');

        Distance := GetEuropeanDistanceBetweenGrids (Grid1, Grid2);
        WriteLn ('European VHF Distance = ', Distance:6:1, ' kilometers');

    UNTIL False;
    END;



PROCEDURE HexConvert;

VAR TempString: Str20;
    TempInt: LONGINT;
    xResult: INTEGER;

    BEGIN
    ClearScreenAndTitle ('CONVERT NUMBERS TO/FROM HEX');

    WriteLn ('This procedure will let you convert a base 10 number to / from HEX.  If you');
    WriteLn ('are entering a HEX (base 16) number, put an H after it.  Otherwise, the');
    WriteLn ('routine will assume it is a base 10 number to be converted to hex.');
    WriteLn;
    WriteLn ('Enter a null string to exit.');
    WriteLn;

    REPEAT
        TempString := UpperCase (GetResponse ('Enter number to convert (put an H after a hex number) : '));

        IF TempString = '' THEN Exit;

        IF StringHas (TempString, 'H') THEN
            BEGIN
            Delete (TempString, Pos ('H', TempString), 1);
            HexToLongInteger (TempString, TempInt, xResult);
            WriteLn (TempInt);
            END
        ELSE
            BEGIN
            Val (TempString, TempInt, xResult);
            WriteHexLongInt (TempInt);
            WriteLn;
            END;

    UNTIL False;
    END;



PROCEDURE HexDump;

{ Procedure to dump a HEX file so you can see what is in it. }

LABEL ContinueSearch;

VAR FileName, ASCIIString: Str20;
    SearchString: Str80;
    FileRead: FILE;
    FileByte: BYTE;
    Key: CHAR;
    SizeOFFIle, NewAddress: LONGINT;
    CharPos: INTEGER;
    FileChar: CHAR;

    BEGIN
    IF ParamStr (2) <> '' THEN
        FileName := ParamStr (2)
    ELSE
        FileName := GetResponse ('Enter file to do hex dump of : ');

    IF (FileName = '') OR NOT FileExists (FileName) THEN Exit;

    Assign (FileRead, FileName);
    Reset  (FileRead, 1);

    ASCIIString := '';

    SizeOfFile := FileSize (FileRead);

    REPEAT
        IF ((FilePos (FileRead) MOD 256) = 0) OR Eof (FileRead) THEN
            BEGIN
            IF (FilePos (FileRead) > 0) OR Eof (FileRead) THEN
                BEGIN
                WriteLn;
                WriteLn;

                REPEAT
                    TextColor (Green);

                    Key := UpCase (GetKey ('ESCAPE, (S)earch, HOME, END, PAGE UP or PAGE DOWN'));

                    IF Key = EscapeKey THEN
                        BEGIN
                        Close (FileRead);
                        GoToXY (1, WhereY);
                        ClrEol;
                        Exit;
                        END;

                    IF Key = 'S' THEN
                        BEGIN
                        GoToXY (1, WhereY);
                        ClrEol;
                        SearchString := GetResponse ('Enter string to search for : ');

                        IF SearchString <> '' THEN
                            BEGIN

                        ContinueSearch:

                            REPEAT
                                BlockRead (FileRead, FileChar, 1);
                                IF FilePos (FileRead) MOD 1000 = 0 THEN PinWheel;
                            UNTIL (FilePos (FileRead) = SizeOfFile) OR (FileChar = SearchString [1]);

                            Seek (FileRead, FilePos (FileRead) - 1);

                            IF FilePos (FileRead) < (SizeOfFile - Length (SearchString)) THEN
                                BEGIN
                                FOR CharPos := 1 TO Length (SearchString) DO
                                    BEGIN
                                    BlockRead (FileRead, FileChar, 1);

                                    IF NOT (SearchString [CharPos] = FileChar) THEN
                                        GoTo ContinueSearch;
                                    END;
                                END
                            ELSE
                                BEGIN
                                GoToXY (1, WhereY);
                                ReportError (SearchString + ' not found!!');
                                WaitForKeyPressed;
                                END;

                            { We found the search string! }

                            NewAddress := FilePos (FileRead) - 16 - Length (SearchString);
                            WHILE (NewAddress MOD 256) <> 0 DO Dec (NewAddress);
                            Seek (FileRead, NewAddress);
                            END;
                        END;

                    IF Key = NullKey THEN Key := ReadKey;

                UNTIL (Key = PageUpKey) OR
                      ((Key = PageDownKey) AND NOT Eof (FileRead)) OR
                      (Key = HomeKey) OR
                      (Key = AltA) OR
                      (Key = 'S') OR
                      (Key = EndKey);

                CASE Key OF
                    PageUpKey:
                        BEGIN
                        NewAddress := FilePos (FileRead);

                        IF NewAddress > 0 THEN
                            NewAddress := NewAddress - 257;

                        WHILE (NewAddress MOD 256) <> 0 DO Dec (NewAddress);

                        IF NewAddress < 0 THEN NewAddress := 0;

                        Seek (FileRead, NewAddress);
                        END;

                    HomeKey:
                        BEGIN
                        NewAddress := 0;
                        Seek (FileRead, NewAddress);
                        END;


                    EndKey:
                        BEGIN
                        NewAddress := FileSize (FileRead) - 1;
                        WHILE ((NewAddress MOD 256) <> 0) DO Dec (NewAddress);
                        Seek (FileRead, NewAddress);
                        END;

                    END;
                END;

            ClrScr;
            TextColor (Yellow);
            WriteLnCenter ('HEX DUMP FOR ' + FileName);
            WriteLn;

            ASCIIString := '';
            END;

        TextColor (Cyan);

        IF (FilePos (FileRead) MOD 16) = 0 THEN
            BEGIN
            WriteHexWord (FilePos (FileRead) DIV 65536);
            WriteHexWord (FilePos (FileRead) MOD 65536);
            Write ('  ');
            END;

        BlockRead (FileRead, FileByte, 1);

        IF (FileByte >= 32) AND (FileByte <= 126) THEN
            ASCIIString := ASCIIString + Chr (FileByte)
        ELSE
            ASCIIString := ASCIIString + '.';

        WriteHexByte (FileByte);
        Write (' ');

        IF (WhereX >= 35) AND (WhereX <= 37) THEN Write (' ');

        IF (FilePos (FileRead) MOD 16) = 0 THEN
            BEGIN
            WriteLn ('   ', ASCIIString);
            ASCIIString := '';
            END;

    UNTIL False;
    END;



PROCEDURE ShowIOPorts;
var buf: PChararray;
   nch,nd,i,nf: integer;
begin
   ClrScr;
   TextColor (Yellow);
   WriteLnCenter ('Serial and Parallel ports');
   TextColor (Cyan);
   WriteLn;
   WriteLn('Here are the Serial and Parallel ports found. The device name');
   WriteLn('is given followed by a description if known. If you have ports');
   WriteLn('that were not found, they can still be used if you know their');
   Writeln('correct device name');
   WriteLn;
   nch := 80;
   nd := 20;
   setlength(buf,nd);
   for i := 0 to nd-1 do getmem(buf[i],nch);
   nf := findserial(buf,nch,nd);
   TextColor (Yellow);
   if (nf = 1) then
      WriteLn(nf,' Serial port found:')
   else
      WriteLn(nf,' Serial ports found:');
   TextColor (Cyan);

   if (nf > nd) then
   begin
      writeln('more ports found than can be printed ',nf,' ',nd);
      nf := nd;
   end;

   for i := 0 to nf-1 do
   begin
      writeln(buf[i]);
   end;

   WriteLn;
   nf := findparallel(buf,nch,nd);
   TextColor (Yellow);
   if (nf = 1) then
      WriteLn(nf,' Parallel port found:')
   else
      WriteLn(nf,' Parallel ports found:');
   TextColor (Cyan);
   if (nf > nd) then
   begin
      writeln('more ports found than can be printed ',nf,' ',nd);
      nf := nd;
   end;
   for i := 0 to nf-1 do
   begin
      writeln(buf[i]);
   end;
   for i := 0 to nd-1 do freemem(buf[i],nch);
end;




PROCEDURE Inductance;

VAR L, F, C: REAL;

    BEGIN
    F := GetReal ('Enter Frequency of resonance (MHz) : ');

    F := F * F;

    F := F * 0.00003948;

    C := GetReal ('Enter Capacitance (pf) or Inductance (uH) : ');

    L := F * C;

    L := 1.0 / L;

    WriteLn (L:3:2, ' uH or pf')
    END;



PROCEDURE PassThrough;

VAR Key: CHAR;
    BaudString: Str20;
    BaudRate: LONGINT;
    dev: str80;
    p1,p2 : serialportx;

    BEGIN
    ClrScr;
    WriteLn ('Serial port pass through.  Connects two serial ports together so that data');
    WriteLn ('flows from one port to the other (and visa versa).');
    WriteLn;

    dev := getresponse('Enter device name for first serial port: ');

    REPEAT
        BaudString := UpperCase (GetResponse ('Enter baud rate : '));
        IF BaudString = '' THEN Exit;
    UNTIL (BaudString =  '300') OR (BaudString = '1200') OR
          (BaudString = '2400') OR (BaudString = '4800') OR
          (BaudString = '9600');

    WriteLn;
    Val (BaudString, BaudRate);

    REPEAT
        Key := UpCase (GetKey ('Enter number of bits (7 or 8) : '));
        IF Key = EscapeKey THEN Exit;
    UNTIL (Key = '7') OR (Key = '8');
    WriteLn;

    p1 := serialportx.create(dev);
    CASE Key OF
        '7': p1.setparams(BaudRate,7,EvenParity,1);
        '8': p1.setparams(BaudRate,8,NoParity,1);
        END;

    dev := getresponse('Enter device name for second serial port: ');

    REPEAT
        BaudString := UpperCase (GetResponse ('Enter baud rate : '));
        IF BaudString = '' THEN Exit;
    UNTIL (BaudString =  '300') OR (BaudString = '1200') OR
          (BaudString = '2400') OR (BaudString = '4800') OR
          (BaudString = '9600');

    WriteLn;
    Val (BaudString, BaudRate);

    REPEAT
        Key := UpCase (GetKey ('Enter number of bits (7 or 8) : '));
        IF Key = EscapeKey THEN Exit;
    UNTIL (Key = '7') OR (Key = '8');
    WriteLn;

    p2 := serialportx.create(dev);
    CASE Key OF
        '7': p2.setparams(BaudRate,7,EvenParity,1);
        '8': p2.setparams(BaudRate,8,NoParity,1);
        END;

    WriteLn;
    WriteLn ('Press ESCAPE to stop');

    REPEAT
        IF KeyPressed THEN
            IF ReadKey = EscapeKey THEN
                Halt;

        IF p1.CharReady THEN
            p2.putChar(p1.ReadChar);

        IF p2.CharReady THEN
            p1.putChar(p2.ReadChar);

    UNTIL False;
    END;



PROCEDURE PacketSimulate;


VAR FreqString, RandomCall, TempString: Str80;
    Frequency: REAL;
    i: integer;
//    Time: TimeRecord;

    BEGIN
//    ClrScr;
    WriteLn ('Simulate large amounts of packet spots.');
    WriteLn;
    WriteLn ('This procedure will generate random packet spots on');
    WriteLn ('standard out.');
    WriteLn;

    WriteLn ('Press ESCAPE key to stop packet spot generation.');

    REPEAT
        IF KeyPressed THEN
           IF ReadKey = EscapeKey THEN
              Exit;


        CASE Random (4) OF
            0: RandomCall := GetRandomLetter +
                             GetRandomNumber +
                             GetRandomLetter +
                             GetRandomLetter;

            1: RandomCall := GetRandomLetter +
                             GetRandomNumber +
                             GetRandomLetter +
                             GetRandomLetter +
                             GetRandomLetter;

            2: RandomCall := GetRandomLetter +
                             GetRandomLetter +
                             GetRandomNumber +
                             GetRandomLetter +
                             GetRandomLetter +
                             GetRandomLetter;

            3: RandomCall := GetRandomLetter +
                             GetRandomLetter +
                             GetRandomNumber +
                             GetRandomLetter;
            END;


        Frequency := (7000000 + Random (50000) + Random (50000)) / 1000.0;

        CASE Random (5) OF
            0: TempString := 'DX de N6TR: ';
            1: TempString := 'DX de K7RAT: ';
            2: TempString := 'DX de WB6ZVC: ';
            3: TempString := 'DX de WA6TUT: ';
            4: TempString := 'DX de KC7KMC: ';
            END;

        WHILE Length (TempString) < 18 DO TempString := TempString + ' ';

        Str (Frequency:5:1, FreqString);

        TempString := TempString + FreqString + '  ' + RandomCall;

        CASE Random (20) OF
            0: TempString := TempString + '  QSX 7255.1';
            1: TempString := TempString + '  7247.3';
            2: TempString := TempString + '  203.5';
            3: TempString := TempString + '  Gus in Helsinki';
            END;

        write(TempString + CarriageReturn + LineFeed);
        flush(stdout);
 //         writeln(TempString);

//        MarkTime (Time);

//        REPEAT millisleep UNTIL ElaspedSec100 (Time) >= 50;

       for i := 1 to 10 do millisleep;
//         millisleep;
    UNTIL False;
    END;




PROCEDURE SunriseSunset;

VAR Lat, Lon: REAL;

    BEGIN
    REPEAT
        Lat := GetReal ('Enter Lat (0 to exit) ');
        IF Lat = 0 THEN Exit;
        Lon := GetReal ('Enter Lon ');

        WriteLn ('Sunrise/Sunset = ', GetSunriseSunsetString (Lat, Lon));
    UNTIL False;
    END;



PROCEDURE StartUpHelp;

    BEGIN
    ClrScr;
    TextColor (Yellow);
    WriteLnCenter ('TR LOG STARTUP HELP SCREEN');
    WriteLn;
    TextColor (Cyan);
    WriteLn ('Legal commands include the following (see manual for details) : ');
    WriteLn;
    WriteLn ('B64Decode BandMap Coax Debug Distance FindFile FootSwitchDebug');
    WriteLn ('Grid Help HexConvert HexDump IOPort HP KeyboardTest, LC LoopBack');
    WriteLn ('NetDebug New NoStdCfg Packet PacketFile PacketInputFile PacketSimulate');
    WriteLn ('PassThrough Port RadioDebug Read Sun TalkDebug Trace UDPSend UDPRx');
    WriteLn ('UnixTime UUDecode ViewRadioDebug');
    WriteLn;
    WriteLn ('Some of these might be legacy DOS commands and are not functional');
    WriteLn;
    END;




PROCEDURE ShowKeyCodes;

VAR Key: CHAR;

    BEGIN
    ClrScr;
    Textcolor (Yellow);
    WriteLnCenter ('KEYCODE Utility');

    REPEAT
        Write ('Press a key - ESCAPE to quit');

        REPEAT UNTIL KeyPressed;

        Key := ReadKey;

        IF Key = EscapeKey THEN
            Exit;

        IF Key = NullKey THEN   { Extended key }
            BEGIN
            GoToXY (1, WhereY);
            ClrEol;
            Write ('Extended key! ');
            Key := ReadKey;
            Write ('Key value = ', Integer (Key));
            END
        ELSE
            BEGIN
            GoToXY (1, WhereY);
            ClrEol;
            Write ('Normal key value = ', Integer (Key));
            END;

    UNTIL False;
    END;



PROCEDURE CoaxLength;

VAR C1, C2, Avg, L1, L2, F1, F2: REAL;
    N: INTEGER;

    BEGIN
    ClrScr;

    TextColor (Yellow);
    WriteLnCenter ('COAX Length Calculator');
    WriteLn;

    F1 := GetReal ('Enter a low impedance frequency (0 to exit) : ');

    IF F1 = 0 THEN Exit;

    F2 := GetReal ('Enter the next highest impedance null (0 to exit) : ');

    IF F2 = 0 THEN Exit;

    L1 := 300 / F1;
    L2 := 300 / F2;

    N := Round ((2 * L2) / (L1 - L2));

    WriteLn ('F1 = ', N, ' quarter wavelenths.');

    C1 := (L1 * N) / 4;
    C2 := (L2 * (N + 2)) / 4;

    Avg := (C1 + C2) / 2;

    WriteLn ('Length from F1 = ', C1:4:2, ' meters.');
    WriteLn ('Length from F2 = ', C2:4:2, ' meters.');
    WriteLn ('Average = ', Avg:4:2, ' meters.');

    WriteLn ('Length from new equation = ', 150 / (F2 - F1):4:2);
    END;



PROCEDURE FreeStartUpScreen;

    BEGIN
    ClrScr;

    TextColor (Yellow);
    WriteLnCenter ('1.06 - Freeware version based on TR Log 6.69');
    WriteLn;
    TextColor (Cyan);

    WriteLn ('This free version only supports the following contests: ARRL Field Day, Region');
    WriteLn ('One Field Day, Japanese DX (JIDX), New Zealand Field Day, South American WW,');
    WriteLn ('the Stew Perry 160, and WRTC 2002.  Other than the contest selection parameters');
    WriteLn ('and associated parameters (such as exchange received and multiplier types),');
    WriteLn ('this is the same as TR Log version 6.68 - released in June 2002.');
    WriteLn;
    WriteLn ('The manual for the program can be downloaded from http://www.qth.com/tr.');
    WriteLn;
    WriteLn ('We hope that after using this program in one of these contests, you will want');
    WriteLn ('to purchase the commercial version of the program, which supports over 50');
    WriteLn ('different contests.  Also, since TR Log is constantly being enhanced, there');
    WriteLn ('will be many new features as well.  You can order the program on the web at');
    WriteLn ('http:\\www.qth.com\tr or from one of the following distributors:');
    WriteLn;
    WriteLn ('NA/SA: George Fremin III; 624 Lost Oak Trail, Johnson City, TX  78636');
    WriteLn ('       Tel: (830) 868-2510; FAX: (512) 732-7099 e-mail: geoiii@kkn.net');
    WriteLn ('   EU: Jon Silvergran; Box 178; SE-83122 OSTERSUND Sweden infor@jonit.com');
    WriteLn ('   JA: Tack Kumagai; PO Box 22 Mitaka; Tokyo 181, Japan je1cka@nal.go.jp');
    WriteLn ('VK/ZL: John McRae; 13 Francis St; Kapunda; So. Australia 5373');
    WriteLn ('       e-mail: vkspojfm@dove.net.au');

    WHILE KeyPressed DO ReadKey;
    WaitForKeyPressed;
    END;




PROCEDURE PacketMess;

VAR Password: Str40;

    BEGIN
    ClearScreenAndTitle ('Welcome to Packet Mess');

    WriteLn ('This is a demonstration only.');

    Password := GetResponse ('Enter password : ');

    IF Length (Password) <> 4 THEN Exit;

    IF Password [1] <> 'K' THEN Exit;
    IF Password [2] <> '1' THEN Exit;
    IF Password [3] <> 'Z' THEN Exit;
    IF Password [4] <> 'M' THEN Exit;

    WriteLn ('Packet Mess Enabled.  May God have mercy on your soul.');

    WaitForKeyPressed;

    PacketMessMode := True;
    END;



PROCEDURE UDPSend;

VAR TempString, IPAddress: STRING;
    Port: LONGINT;
    Socket: LONGINT;

    BEGIN
    IPAddress := GetREsponse ('Enter IP Address (none to abort) : ');
    IF IPAddress = '' THEN Halt;
    Port := GetValue ('Enter port number (zero to abort) : ');
    IF Port = 0 THEN Halt;

    IF OpenUDPPortForOutput (IPAddress, Port, Socket) THEN
        WriteLn ('Port open.  Socket = ', Socket)
    ELSE
        BEGIN
        WriteLn ('Port not open');
        WaitForKeyPressed;
        Halt;
        END;

    REPEAT
        TempString := GetResponse ('Enter text to send (none to exit) : ');
        IF TempString = '' THEN Halt;
        FPSend (Socket, @TempString [1], Length (TempString), 0);
    UNTIL False;
    END;



PROCEDURE UDPRX;

VAR Port: LONGINT;
    SocketAddr: TINetSockAddr;
    Socket: LONGINT;
    BytesRead: INTEGER;
    FDS: Tfdset;
    ConnectResult: INTEGER;
    Index: INTEGER;

    BEGIN
    Port := GetValue ('Enter port number (zero to abort) : ');
    IF Port = 0 THEN Halt;

    Socket := fpSocket (AF_INET, SOCK_DGRAM, IPPROTO_UDP);

    WriteLn ('Socket = ', Socket);

    SocketAddr.sin_family := AF_INET;
    SocketAddr.sin_port := htons (Port);
    SocketAddr.sin_addr.s_addr := INADDR_ANY;  { No IP address filter }

    ConnectResult := fpBind (Socket, @SocketAddr, SizeOf (SocketAddr));

    IF ConnectResult <> 0 THEN
        BEGIN
        WriteLn ('Unable to bind to UDP port ', Port);
        Halt;
        END;

    WriteLn ('Listening to port ', Port, '.  Press ESCAPE key to exit');

    REPEAT
        { Check to see if something has come in the port }

        fpFd_zero (FDS);
        fpFd_set (Socket, FDS);
        fpSelect (Socket+1, @FDS, nil, nil, 0);

        IF fpFd_IsSet (Socket, FDS) <> 0 THEN   { We have data }
            BEGIN
            BytesRead := fpRecv (Socket, @UDPReceiveBuffer, 4095, 0);

            IF BytesRead > 0 THEN
                BEGIN
                FOR Index := 0 TO BytesRead - 1 DO
                    Write (UDPReceiveBuffer [Index]);
                WriteLn;
                END;
            END;

        { Check to see if ESCAPE Key pressed }

        IF KeyPressed THEN
            IF ReadKey = EscapeKey THEN Halt;
    UNTIL False;
    END;



{ This is a copy of what is in 2BSIQSUBS }

FUNCTION ControlAltOrShiftKeyAction (KeyboardRecord: FileRecord; VAR KeyStatus: KeyStatusRecord): BOOLEAN;

{ Will look to see if the keyboard record indicates if a control, alt or shift key has been pressed
  or unpressed and update the flags in the KeyStatus record.  Returns TRUE if a key was processed }

    BEGIN
    ControlAltOrShiftKeyAction := True;  { Default if we exit }

    { KB_Value = 2 seems to be if the key is repeating when held down for a long time }

    WITH KeyboardRecord DO
      CASE KB_Code OF
        29: BEGIN   { LeftControlKey }
            KeyStatus.LeftControlKeyPressed := (KB_Value = 1) OR (KB_Value = 2);
            Exit;
            END;

        42: BEGIN  { LeftShiftKey }
            KeyStatus.LeftShiftKeyPressed := (KB_Value = 1) OR (KB_Value = 2);
            Exit;
            END;

        54: BEGIN  { RightShiftKey }
            KeyStatus.RightShiftKeyPressed := (KB_Value = 1) OR (KB_Value = 2);
            Exit;
            END;

        56: BEGIN  { LeftAltKey }
            KeyStatus.LeftAltKeyPressed := (KB_Value = 1) OR (KB_Value = 2);
            Exit;
            END;

        97: BEGIN  { RightControlKey }
            KeyStatus.RightControlKeyPressed := (KB_Value = 1) OR (KB_Value = 2);
            Exit;
            END;

       100: BEGIN  { RightAltKey }
            KeyStatus.RightAltKeyPressed := (KB_Value = 1) OR (KB_Value = 2);
            Exit;
            END;

        END;  { of case }

    ControlAltOrShiftKeyAction := False;
    END;



PROCEDURE ProcessKeyboardRecord (KeyboardRecord: FileRecord; VAR KeyStatus: KeyStatusRecord);

{ Looks at the data in KB_Type, KB_Code and KB_Value and updates the values in the KeyStatus
  record as appropriate.  If we have something to report back with ReadKey - it will set the
  KeyPressed value to TRUE.  If is assumed KeyPressed is FALSE or we wouldn't be here }

VAR ControlKey, AltKey, ShiftKey: BOOLEAN;

    BEGIN
    { We only look at the record if the KB_Type = 1 }

    IF KeyboardRecord.KB_Type <> 1 THEN Exit;

    { See if this record is indicating the change of state of an Alt/Shift/Control key }

    IF ControlAltOrShiftKeyAction (KeyboardRecord, KeyStatus) THEN Exit; { Nothing to report }

    { If this is indicating that a key has been released - we really don't care }

    IF KeyboardRecord.KB_Value = 0 THEN Exit;

    { Nice to clear these out so they don't accumulate }

    WHILE KeyPressed DO ReadKey;

    { Most likely values that we will be returnning with }

    KeyStatus.KeyPressedCode := KeyboardRecord.KB_Code;
    KeyStatus.KeyChar := Chr (0);
    KeyStatus.ExtendedKey := False;
    KeyStatus.KeyPressed := True;

    ControlKey := KeyStatus.LeftControlKeyPressed OR KeyStatus.RightControlKeyPressed;
    AltKey     := KeyStatus.LeftAltKeyPressed OR KeyStatus.RightAltKeyPressed;
    ShiftKey   := KeyStatus.LeftShiftKeyPressed OR KeyStatus.RightShiftKeyPressed;

    CASE KeyboardRecord.KB_Code OF
         1: KeyStatus.KeyChar := EscapeKey;     { Escape key }

         2: BEGIN
            KeyStatus.KeyChar := '1';
            IF ShiftKey THEN KeyStatus.KeyChar := '!';
            IF AltKey THEN BEGIN KeyStatus.KeyChar := Alt1; KeyStatus.ExtendedKey := True; END;
            END;

         3: BEGIN
            KeyStatus.KeyChar := '2';
            IF ShiftKey THEN KeyStatus.KeyChar := '@';
            IF AltKey THEN BEGIN KeyStatus.KeyChar := Alt2; KeyStatus.ExtendedKey := True; END;
            END;

         4: BEGIN
            KeyStatus.KeyChar := '3';
            IF ShiftKey THEN KeyStatus.KeyChar := '#';
            IF AltKey THEN BEGIN KeyStatus.KeyChar := Alt3; KeyStatus.ExtendedKey := True; END;
            END;

         5: BEGIN
            KeyStatus.KeyChar := '4';
            IF ShiftKey THEN KeyStatus.KeyChar := '$';
            IF AltKey THEN BEGIN KeyStatus.KeyChar := Alt4; KeyStatus.ExtendedKey := True; END;
            END;

         6: BEGIN
            KeyStatus.KeyChar := '5';
            IF ShiftKey THEN KeyStatus.KeyChar := '%';
            IF AltKey THEN BEGIN KeyStatus.KeyChar := Alt5; KeyStatus.ExtendedKey := True; END;
            END;

         7: BEGIN
            KeyStatus.KeyChar := '6';
            IF ShiftKey THEN KeyStatus.KeyChar := '^';
            IF AltKey THEN BEGIN KeyStatus.KeyChar := Alt6; KeyStatus.ExtendedKey := True; END;
            END;

         8: BEGIN
            KeyStatus.KeyChar := '7';
            IF ShiftKey THEN KeyStatus.KeyChar := '&';
            IF AltKey THEN BEGIN KeyStatus.KeyChar := Alt7; KeyStatus.ExtendedKey := True; END;
            END;

         9: BEGIN
            KeyStatus.KeyChar := '8';
            IF ShiftKey THEN KeyStatus.KeyChar := '*';
            IF AltKey THEN BEGIN KeyStatus.KeyChar := Alt8; KeyStatus.ExtendedKey := True; END;
            END;

        10: BEGIN
            KeyStatus.KeyChar := '9';
            IF ShiftKey THEN KeyStatus.KeyChar := '(';
            IF AltKey THEN BEGIN KeyStatus.KeyChar := Alt9; KeyStatus.ExtendedKey := True; END;
            END;

        11: BEGIN
            KeyStatus.KeyChar := '0';
            IF ShiftKey THEN KeyStatus.KeyChar := ')';
            IF AltKey THEN BEGIN KeyStatus.KeyChar := Alt0; KeyStatus.ExtendedKey := True; END;
            END;

        12: BEGIN
            KeyStatus.KeyChar := '-';
            IF ShiftKey THEN KeyStatus.KeyChar := '_';
            IF ControlKey THEN KeyStatus.KeyChar := ControlDash;  { Not extended }
            IF AltKey THEN BEGIN KeyStatus.KeyChar := AltDash; KeyStatus.ExtendedKey := True; END;
            END;

        13: BEGIN
            KeyStatus.KeyChar := '=';
            IF ShiftKey THEN KeyStatus.KeyChar := '+';
            IF AltKey THEN BEGIN KeyStatus.KeyChar := AltEqual; KeyStatus.ExtendedKey := True; END;
            END;

        14: KeyStatus.KeyChar := Backspace;     { Backspace }

        15: IF ShiftKey THEN                    { Tab }
                KeyStatus.KeyChar := ShiftTab
            ELSE
                KeyStatus.KeyChar := TabKey;

        16: BEGIN
            KeyStatus.KeyChar := 'q';
            IF ShiftKey THEN KeyStatus.KeyChar := 'Q';
            IF ControlKey THEN KeyStatus.KeyChar := ControlQ;
            IF AltKey THEN BEGIN KeyStatus.KeyChar := AltQ; KeyStatus.ExtendedKey := True; END;
            END;

        17: BEGIN
            KeyStatus.KeyChar := 'w';
            IF ShiftKey THEN KeyStatus.KeyChar := 'W';
            IF ControlKey THEN KeyStatus.KeyChar := ControlW;
            IF AltKey THEN BEGIN KeyStatus.KeyChar := AltW; KeyStatus.ExtendedKey := True; END;
            END;

        18: BEGIN
            KeyStatus.KeyChar := 'e';
            IF ShiftKey THEN KeyStatus.KeyChar := 'E';
            IF ControlKey THEN KeyStatus.KeyChar := ControlE;
            IF AltKey THEN BEGIN KeyStatus.KeyChar := AltE; KeyStatus.ExtendedKey := True; END;
            END;

        19: BEGIN
            KeyStatus.KeyChar := 'r';
            IF ShiftKey THEN KeyStatus.KeyChar := 'R';
            IF ControlKey THEN KeyStatus.KeyChar := ControlR;
            IF AltKey THEN BEGIN KeyStatus.KeyChar := AltR; KeyStatus.ExtendedKey := True; END;
            END;

        20: BEGIN
            KeyStatus.KeyChar := 't';
            IF ShiftKey THEN KeyStatus.KeyChar := 'T';
            IF ControlKey THEN KeyStatus.KeyChar := ControlT;
            IF AltKey THEN BEGIN KeyStatus.KeyChar := AltT; KeyStatus.ExtendedKey := True; END;
            END;

        21: BEGIN
            KeyStatus.KeyChar := 'y';
            IF ShiftKey THEN KeyStatus.KeyChar := 'Y';
            IF ControlKey THEN KeyStatus.KeyChar := ControlY;
            IF AltKey THEN BEGIN KeyStatus.KeyChar := AltY; KeyStatus.ExtendedKey := True; END;
            END;

        22: BEGIN
            KeyStatus.KeyChar := 'u';
            IF ShiftKey THEN KeyStatus.KeyChar := 'U';
            IF ControlKey THEN KeyStatus.KeyChar := ControlU;
            IF AltKey THEN BEGIN KeyStatus.KeyChar := AltU; KeyStatus.ExtendedKey := True; END;
            END;

        23: BEGIN
            KeyStatus.KeyChar := 'i';
            IF ShiftKey THEN KeyStatus.KeyChar := 'I';
            IF ControlKey THEN KeyStatus.KeyChar := ControlI;
            IF AltKey THEN BEGIN KeyStatus.KeyChar := AltI; KeyStatus.ExtendedKey := True; END;
            END;

        24: BEGIN
            KeyStatus.KeyChar := 'o';
            IF ShiftKey THEN KeyStatus.KeyChar := 'O';
            IF ControlKey THEN KeyStatus.KeyChar := ControlO;
            IF AltKey THEN BEGIN KeyStatus.KeyChar := AltO; KeyStatus.ExtendedKey := True; END;
            END;

        25: BEGIN
            KeyStatus.KeyChar := 'p';
            IF ShiftKey THEN KeyStatus.KeyChar := 'P';
            IF ControlKey THEN KeyStatus.KeyChar := ControlP;
            IF AltKey THEN BEGIN KeyStatus.KeyChar := AltP; KeyStatus.ExtendedKey := True; END;
            END;


        26: BEGIN
            KeyStatus.KeyChar := '[';
            IF ShiftKey THEN KeyStatus.KeyChar := '{';
            IF ControlKey THEN KeyStatus.KeyChar := ControlLeftBracket;
            END;

        27: BEGIN
            KeyStatus.KeyChar := ']';
            IF ShiftKey THEN KeyStatus.KeyChar := '}';
            IF ControlKey THEN KeyStatus.KeyChar := ControlRightBracket;
            END;

        28: BEGIN                               { Carriage Return }
            KeyStatus.KeyChar := CarriageReturn;
            IF ControlKey THEN KeyStatus.ExtendedKey := True;  { Control-Enter }

            { AltEnter does weird stuff with the window - likely I never see it }

            IF AltKey THEN KeyStatus.ExtendedKey := True;   { Treat the same as control-enter }
            END;

        { 29: We don't need the left control key - it does not generate a response }

        30: BEGIN
            KeyStatus.KeyChar := 'a';
            IF ShiftKey THEN KeyStatus.KeyChar := 'A';
            IF ControlKey THEN KeyStatus.KeyChar := ControlA;
            IF AltKey THEN BEGIN KeyStatus.KeyChar := AltA; KeyStatus.ExtendedKey := True; END;
            END;

        31: BEGIN
            KeyStatus.KeyChar := 's';
            IF ShiftKey THEN KeyStatus.KeyChar := 'S';
            IF ControlKey THEN KeyStatus.KeyChar := ControlS;
            IF AltKey THEN BEGIN KeyStatus.KeyChar := AltS; KeyStatus.ExtendedKey := True; END;
            END;

        32: BEGIN
            KeyStatus.KeyChar := 'd';
            IF ShiftKey THEN KeyStatus.KeyChar := 'D';
            IF ControlKey THEN KeyStatus.KeyChar := ControlD;
            IF AltKey THEN BEGIN KeyStatus.KeyChar := AltD; KeyStatus.ExtendedKey := True; END;
            END;

        33: BEGIN
            KeyStatus.KeyChar := 'f';
            IF ShiftKey THEN KeyStatus.KeyChar := 'F';
            IF ControlKey THEN KeyStatus.KeyChar := ControlF;
            IF AltKey THEN BEGIN KeyStatus.KeyChar := AltF; KeyStatus.ExtendedKey := True; END;
            END;

        34: BEGIN
            KeyStatus.KeyChar := 'g';
            IF ShiftKey THEN KeyStatus.KeyChar := 'G';
            IF ControlKey THEN KeyStatus.KeyChar := ControlG;
            IF AltKey THEN BEGIN KeyStatus.KeyChar := AltG; KeyStatus.ExtendedKey := True; END;
            END;

        35: BEGIN
            KeyStatus.KeyChar := 'h';
            IF ShiftKey THEN KeyStatus.KeyChar := 'H';
            IF ControlKey THEN KeyStatus.KeyChar := ControlH;
            IF AltKey THEN BEGIN KeyStatus.KeyChar := AltH; KeyStatus.ExtendedKey := True; END;
            END;

        36: BEGIN
            KeyStatus.KeyChar := 'j';
            IF ShiftKey THEN KeyStatus.KeyChar := 'J';
            IF ControlKey THEN KeyStatus.KeyChar := ControlJ;
            IF AltKey THEN BEGIN KeyStatus.KeyChar := AltJ; KeyStatus.ExtendedKey := True; END;
            END;

        37: BEGIN
            KeyStatus.KeyChar := 'k';
            IF ShiftKey THEN KeyStatus.KeyChar := 'K';
            IF ControlKey THEN KeyStatus.KeyChar := ControlK;
            IF AltKey THEN BEGIN KeyStatus.KeyChar := AltK; KeyStatus.ExtendedKey := True; END;
            END;

        38: BEGIN
            KeyStatus.KeyChar := 'l';
            IF ShiftKey THEN KeyStatus.KeyChar := 'L';
            IF ControlKey THEN KeyStatus.KeyChar := ControlL;
            IF AltKey THEN BEGIN KeyStatus.KeyChar := AltL; KeyStatus.ExtendedKey := True; END;
            END;

        39: IF ShiftKey THEN                    { ; key }
                KeyStatus.KeyChar := ':'
            ELSE
                KeyStatus.KeyChar := ';';

        40: IF ShiftKey THEN                    { ' key }
                KeyStatus.KeyChar := '"'
            ELSE
                KeyStatus.KeyChar := '''';

        41: IF ShiftKey THEN                    { ` key }
                KeyStatus.KeyChar := '~'
            ELSE
                KeyStatus.KeyChar := '`';

        43: BEGIN
            KeyStatus.KeyChar := '\';
            IF ShiftKey THEN KeyStatus.KeyChar := '|';
            IF ControlKey THEN KeyStatus.KeyChar := ControlBackSlash;
            END;

        44: BEGIN
            KeyStatus.KeyChar := 'z';
            IF ShiftKey THEN KeyStatus.KeyChar := 'Z';
            IF ControlKey THEN KeyStatus.KeyChar := ControlZ;
            IF AltKey THEN BEGIN KeyStatus.KeyChar := AltZ; KeyStatus.ExtendedKey := True; END;
            END;

        45: BEGIN
            KeyStatus.KeyChar := 'x';
            IF ShiftKey THEN KeyStatus.KeyChar := 'X';
            IF ControlKey THEN KeyStatus.KeyChar := ControlX;
            IF AltKey THEN BEGIN KeyStatus.KeyChar := AltX; KeyStatus.ExtendedKey := True; END;
            END;

        46: BEGIN
            KeyStatus.KeyChar := 'c';
            IF ShiftKey THEN KeyStatus.KeyChar := 'C';
            IF ControlKey THEN KeyStatus.KeyChar := ControlC;
            IF AltKey THEN BEGIN KeyStatus.KeyChar := AltC; KeyStatus.ExtendedKey := True; END;
            END;

        47: BEGIN
            KeyStatus.KeyChar := 'v';
            IF ShiftKey THEN KeyStatus.KeyChar := 'V';
            IF ControlKey THEN KeyStatus.KeyChar := ControlV;
            IF AltKey THEN BEGIN KeyStatus.KeyChar := AltV; KeyStatus.ExtendedKey := True; END;
            END;

        48: BEGIN
            KeyStatus.KeyChar := 'b';
            IF ShiftKey THEN KeyStatus.KeyChar := 'B';
            IF ControlKey THEN KeyStatus.KeyChar := ControlB;
            IF AltKey THEN BEGIN KeyStatus.KeyChar := AltB; KeyStatus.ExtendedKey := True; END;
            END;

        49: BEGIN
            KeyStatus.KeyChar := 'n';
            IF ShiftKey THEN KeyStatus.KeyChar := 'N';
            IF ControlKey THEN KeyStatus.KeyChar := ControlN;
            IF AltKey THEN BEGIN KeyStatus.KeyChar := AltN; KeyStatus.ExtendedKey := True; END;
            END;

        50: BEGIN
            KeyStatus.KeyChar := 'm';
            IF ShiftKey THEN KeyStatus.KeyChar := 'M';
            IF ControlKey THEN KeyStatus.KeyChar := ControlM;
            IF AltKey THEN BEGIN KeyStatus.KeyChar := AltM; KeyStatus.ExtendedKey := True; END;
            END;

        51: BEGIN
            KeyStatus.KeyChar := ',';
            IF ShiftKey THEN KeyStatus.KeyChar := '<';
            END;

        52: BEGIN
            KeyStatus.KeyChar := '.';
            IF ShiftKey THEN KeyStatus.KeyChar := '>';
            END;

        53: BEGIN                               { F1 }
            KeyStatus.KeyChar := '/';
            IF ShiftKey THEN KeyStatus.KeyChar := '?';
            END;

        { 54: TBSIQ_ReadKey := TBSIQ_RightShiftKey; }
        { 55: TBSIQ_ReadKey := TBSIQ_NumPadStar; }
        { 56: TBSIQ_ReadKey := TBSIQ_LeftAltKey; }

        57: BEGIN
            KeyStatus.KeyChar := ' ';
            END;

        59: BEGIN                               { F1 }
            KeyStatus.ExtendedKey := True;
            KeyStatus.KeyChar := F1;
            IF ControlKey THEN KeyStatus.KeyChar := ControlF1;
            IF ShiftKey THEN KeyStatus.KeyChar := ShiftF1;
            IF AltKey THEN KeyStatus.KeyChar := AltF1;
            END;

        60: BEGIN                               { F2 }
            KeyStatus.ExtendedKey := True;
            KeyStatus.KeyChar := F2;
            IF ControlKey THEN KeyStatus.KeyChar := ControlF2;
            IF ShiftKey THEN KeyStatus.KeyChar := ShiftF2;
            IF AltKey THEN KeyStatus.KeyChar := AltF2;
            END;

        61: BEGIN                               { F3 }
            KeyStatus.ExtendedKey := True;
            KeyStatus.KeyChar := F3;
            IF ControlKey THEN KeyStatus.KeyChar := ControlF3;
            IF ShiftKey THEN KeyStatus.KeyChar := ShiftF3;
            IF AltKey THEN KeyStatus.KeyChar := AltF3;
            END;

        62: BEGIN                               { F4 }
            KeyStatus.ExtendedKey := True;
            KeyStatus.KeyChar := F4;
            IF ControlKey THEN KeyStatus.KeyChar := ControlF4;
            IF ShiftKey THEN KeyStatus.KeyChar := ShiftF4;
            IF AltKey THEN KeyStatus.KeyChar := AltF4;
            END;

        63: BEGIN                               { F5 }
            KeyStatus.ExtendedKey := True;
            KeyStatus.KeyChar := F5;
            IF ControlKey THEN KeyStatus.KeyChar := ControlF5;
            IF ShiftKey THEN KeyStatus.KeyChar := ShiftF5;
            IF AltKey THEN KeyStatus.KeyChar := AltF5;
            END;

        64: BEGIN                               { F6 }
            KeyStatus.ExtendedKey := True;
            KeyStatus.KeyChar := F6;
            IF ControlKey THEN KeyStatus.KeyChar := ControlF6;
            IF ShiftKey THEN KeyStatus.KeyChar := ShiftF6;
            IF AltKey THEN KeyStatus.KeyChar := AltF6;
            END;

        65: BEGIN                               { F7 }
            KeyStatus.ExtendedKey := True;
            KeyStatus.KeyChar := F7;
            IF ControlKey THEN KeyStatus.KeyChar := ControlF7;
            IF ShiftKey THEN KeyStatus.KeyChar := ShiftF7;
            IF AltKey THEN KeyStatus.KeyChar := AltF7;
            END;

        66: BEGIN                               { F8 }
            KeyStatus.ExtendedKey := True;
            KeyStatus.KeyChar := F8;
            IF ControlKey THEN KeyStatus.KeyChar := ControlF8;
            IF ShiftKey THEN KeyStatus.KeyChar := ShiftF8;
            IF AltKey THEN KeyStatus.KeyChar := AltF8;
            END;

        67: BEGIN                               { F9 }
            KeyStatus.ExtendedKey := True;
            KeyStatus.KeyChar := F9;
            IF ControlKey THEN KeyStatus.KeyChar := ControlF9;
            IF ShiftKey THEN KeyStatus.KeyChar := ShiftF9;
            IF AltKey THEN KeyStatus.KeyChar := AltF9;
            END;

        68: BEGIN                               { F10 }
            KeyStatus.ExtendedKey := True;
            KeyStatus.KeyChar := F10;
            IF ControlKey THEN KeyStatus.KeyChar := ControlF10;
            IF ShiftKey THEN KeyStatus.KeyChar := ShiftF10;
            IF AltKey THEN KeyStatus.KeyChar := AltF10;
            END;

        { 69: TBSIQ_ReadKey := TBSIQ_NumLock; }
        { 71: TBSIQ_ReadKey := TBSIQ_NumPad7; }
        { 72: TBSIQ_ReadKey := TBSIQ_NumPad8; }
        { 73: TBSIQ_ReadKey := TBSIQ_NumPad9; }
        { 74: TBSIQ_ReadKey := TBSIQ_NumPadDash; }
        { 75: TBSIQ_ReadKey := TBSIQ_NumPad4; }
        { 76: TBSIQ_ReadKey := TBSIQ_NumPad5; }
        { 77: TBSIQ_ReadKey := TBSIQ_NumPad6; }
        { 78: TBSIQ_ReadKey := TBSIQ_NumPadPlus; }
        { 79: TBSIQ_ReadKey := TBSIQ_NumPad1; }

        { 80: TBSIQ_ReadKey := TBSIQ_NumPad2; }
        { 81: TBSIQ_ReadKey := TBSIQ_NumPad3; }
        { 82: TBSIQ_ReadKey := TBSIQ_NumPad0; }
        { 83: TBSIQ_ReadKey := TBSIQ_NumPadPeriod; }

        87: BEGIN                               { F11 }
            KeyStatus.ExtendedKey := True;
            KeyStatus.KeyChar := F11;
            IF ControlKey THEN KeyStatus.KeyChar := ControlF11;
            IF ShiftKey THEN KeyStatus.KeyChar := ShiftF11;
            IF AltKey THEN KeyStatus.KeyChar := AltF11;
            END;

        88: BEGIN                               { F12 }
            KeyStatus.ExtendedKey := True;
            KeyStatus.KeyChar := F12;
            IF ControlKey THEN KeyStatus.KeyChar := ControlF12;
            IF ShiftKey THEN KeyStatus.KeyChar := ShiftF12;
            IF AltKey THEN KeyStatus.KeyChar := AltF12;
            END;

        { 96: TBSIQ_ReadKey := TBSIQ_NumPadEnter; }
        { 97: TBSIQ_ReadKey := TBSIQ_RightControlKey; }
        { 98: TBSIQ_ReadKey := TBSIQ_NumPadSlash; }
       { 100: TBSIQ_ReadKey := TBSIQ_RightAltKey; }

       102: BEGIN                              { Home key }
            KeyStatus.ExtendedKey := True;
            KeyStatus.KeyChar := HomeKey;
            IF ControlKey THEN KeyStatus.KeyChar := ControlHome;
            END;

       103: BEGIN                              { Up Arrow }
            KeyStatus.ExtendedKey := True;
            KeyStatus.KeyChar := UpArrow;
            IF ControlKey THEN KeyStatus.KeyChar := ControlUpArrow;
            IF AltKey THEN KeyStatus.KeyChar := AltUpArrow;
            END;

       73, 104: BEGIN                               { Page Up }
                KeyStatus.ExtendedKey := True;
                KeyStatus.KeyChar := PageUpKey;
                IF ControlKey THEN KeyStatus.KeyChar := ControlPageUp;
                END;

       105: BEGIN                               { Left arrow }
            KeyStatus.ExtendedKey := True;
            KeyStatus.KeyChar := LeftArrow;
            IF ControlKey THEN KeyStatus.KeyChar := ControlLeftArrow;
            END;

       106: BEGIN                               { Right arrow }
            KeyStatus.ExtendedKey := True;
            KeyStatus.KeyChar := RightArrow;
            IF ControlKey THEN KeyStatus.KeyChar := ControlRightArrow;
            END;


       107: BEGIN                               { End key }
            KeyStatus.ExtendedKey := True;
            KeyStatus.KeyChar := EndKey;
            IF ControlKey THEN KeyStatus.KeyChar := ControlEnd;
            IF AltKey THEN KeyStatus.KeyChar := AltEnd;     { Dec 2026: classic hunt mode }
            END;

       108: BEGIN                               { Down Arrow }
            KeyStatus.ExtendedKey := True;
            KeyStatus.KeyChar := DownArrow;
            IF ControlKey THEN KeyStatus.KeyChar := ControlDownArrow;
            IF AltKey THEN KeyStatus.KeyChar := AltDownArrow;
            END;

       81, 109: BEGIN                               { Page Down}
                KeyStatus.ExtendedKey := True;
                KeyStatus.KeyChar := PageDownKey;
                IF ControlKey THEN KeyStatus.KeyChar := ControlPageDown;
                END;

       110: BEGIN                               { Insert }
            KeyStatus.ExtendedKey := True;
            KeyStatus.KeyChar := InsertKey;
            IF ControlKey THEN KeyStatus.KeyChar := ControlInsert;
            IF AltKey THEN KeyStatus.KeyChar := AltInsert;
            END;

       111: BEGIN                               { Delete }
            KeyStatus.ExtendedKey := True;
            KeyStatus.KeyChar := DeleteKey;
            IF ControlKey THEN KeyStatus.KeyChar := ControlDelete;
            IF AltKey THEN KeyStatus.KeyChar := AltDelete;
            END;

        { These are for K5TR's apple keyboard }

        183: BEGIN                               { Apple F13 }
             KeyStatus.ExtendedKey := True;
             KeyStatus.KeyChar := ControlF3;
             END;

        184: BEGIN                               { Apple F14 }
             KeyStatus.ExtendedKey := True;
             KeyStatus.KeyChar := ControlF4;
             END;

        185: BEGIN                               { Apple F15 }
             KeyStatus.ExtendedKey := True;
             KeyStatus.KeyChar := ControlF5;
             END;

        END;  { of case }
    END;



PROCEDURE KeyBoardTest;

{ Intended to be used to debug using two keyboards for TBSIQ }

VAR FileInfo: SearchRec;
    FirstKeyboardAddress, TimeOut, Address, NumberFiles: INTEGER;
    KBData: ARRAY [0..10] OF KeyboardFileRecord;
    KeyboardDataRecord: FileRecord;
    Keyboard1Found, Keyboard2Found: BOOLEAN;
    KeyStatus: KeyStatusRecord;
    FDS: Tfdset;
    Radio1KeyStatus: KeyStatusRecord;
    Radio2KeyStatus: KeyStatusRecord;

    BEGIN
    ClearScreenAndTitle ('KEYBOARD TEST');
    WriteLn ('This procedure will perform the same process to initilize two keyboards that');
    WritELn ('is used for 2BSIQ operation.  It will hopefully give more information about');
    WriteLn ('is being done to enable debugging.');
    WriteLn;

    IF NOT OkayToProceed THEN Exit;

    WriteLn ('Examining the directory /dev/input/by-path/ for keyboard entries.');

    NumberFiles := 0;
    FirstKeyboardAddress := -1;

    FindFirst ('/dev/input/by-path/*-kbd', Archive, FileInfo);

    WHILE DosError = 0 DO
        BEGIN
        WITH KBData [Numberfiles] DO
            BEGIN
            FileName := Fileinfo.Name;
            FileID := 0;

            IF NOT StringHas (Filename, 'usbv2') THEN
                BEGIN
                Inc (NumberFiles);
                WriteLn (NumberFiles, ': ', Filename);
                END;
            END;

        FindNext (FileInfo);
        END;

    WriteLn ('There were ', NumberFiles, ' keyboard entries found.');

    IF NumberFiles < 2 THEN
        BEGIN
        WriteLn ('Unable to find at least two keyboards');
        Exit;
        END;

    WriteLn ('Attempting to open the keyboard entries');

    FOR Address := 0 TO NumberFiles - 1 DO
        WITH KBData [Address] DO
            FileID := FpOpen ('/dev/input/by-path/' + FileName, O_RdOnly);

    Keyboard1Found := False;
    Keyboard2Found := False;

    WriteLn ('Press a key on the Radio 1 keyboard');

    TimeOut := 0;

    REPEAT
        FOR Address := 0 TO NumberFiles - 1 DO
            WITH KBData [Address] DO
                BEGIN
                WITH KeyStatus DO
                    BEGIN
                    KeyPressedCode := 0;
                    KeyPressed             := FALSE;
                    ExtendedKey            := FALSE;
                    ExtendedKeyNullSent    := FALSE;
                    LeftShiftKeyPressed    := FALSE;
                    RightShiftKeyPressed   := FALSE;
                    LeftAltKeyPressed      := FALSE;
                    RightAltKeyPressed     := FALSE;
                    LeftControlKeyPressed  := FALSE;
                    RightControlKeyPressed := FALSE;
                    END;

                fpfd_set (FileID, FDS);
                fpSelect (FileID + 1, @FDS, nil, nil, 0);

                IF fpfd_ISSET (FileID, FDS) > 0 THEN
                    BEGIN
                    FPRead (FileID, KeyboardDataRecord, SizeOf (KeyboardDataRecord));

                    ProcessKeyboardRecord (KeyboardDataRecord, Radio1KeyStatus);

                    IF Radio1KeyStatus.KeyPressed THEN
                        BEGIN
                        FirstKeyboardAddress := Address;
                        R1KeyboardID := FileID;
                        Keyboard1Found := True;
                        FileID := 0;
                        Break;
                        END;
                    END;
                END;

        MilliSleep;
        Inc (TimeOut);
    UNTIL Keyboard1Found OR (TimeOut > 10000);

    IF TimeOut > 10000 THEN
        BEGIN
        WriteLn ('TIMEOUT!!  No keystrokes found after 10 seconds!');
        Halt;
        END;

    WriteLn ('First keyboard detected!  Now, press a key on the 2nd keyboard...');

    TimeOut := 0;

    REPEAT
        FOR Address := 0 TO NumberFiles - 1 DO
            IF Address <> FirstKeyboardAddress THEN { skip over first keyboard }
                WITH KBData [Address] DO
                    IF FileID > 0 THEN
                        BEGIN
                        WITH KeyStatus DO
                            BEGIN
                            KeyPressedCode := 0;
                            KeyPressed             := FALSE;
                            ExtendedKey            := FALSE;
                            ExtendedKeyNullSent    := FALSE;
                            LeftShiftKeyPressed    := FALSE;
                            RightShiftKeyPressed   := FALSE;
                            LeftAltKeyPressed      := FALSE;
                            RightAltKeyPressed     := FALSE;
                            LeftControlKeyPressed  := FALSE;
                            RightControlKeyPressed := FALSE;
                            END;

                        fpfd_zero (FDS);
                        fpfd_set (FileID, FDS);
                        fpSelect (FileID + 1, @FDS, nil, nil, 0);

                        IF fpfd_ISSET (FileID, FDS) > 0 THEN
                            BEGIN
                            FPRead (FileID, KeyboardDataRecord, SizeOf (KeyboardDataRecord));

                            ProcessKeyboardRecord (KeyboardDataRecord, KeyStatus);

                            IF KeyStatus.KeyPressed THEN
                                BEGIN
                                R2KeyboardID := FileID;
                                Keyboard2Found := True;
                                FileID := 0;
                                Break;
                                END;
                            END;
                        END;

        MilliSleep;
        Inc (TimeOut);
    UNTIL Keyboard2Found OR (TimeOut > 10000);

    IF TimeOut > 10000 THEN
        BEGIN
        WriteLn ('TIMEOUT!!  Second keyboard not detected.');
        Halt;
        END;

    WriteLn ('Second keyboard successfully detected');

    WHILE KeyPressed DO ReadKey;
    ReadKey;
    END;



    BEGIN
    Doing2BSIQ := False;    { Global used for some hacking to change behavior }
    END.
