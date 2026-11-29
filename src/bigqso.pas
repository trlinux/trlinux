UNIT BigQSO;

{ Nov-2026 BIG QSO NUMBERS.  When enabled (config or Ctrl-J), TR writes the QSO number
  each TBSIQ radio is about to send into BIGQSO1.TXT and BIGQSO2.TXT in the log
  directory, and starts the big-qso-numbers helper which shows them in two large
  windows the operator can move.  The text is "<number> <band>" or empty when no
  number is shown.  OFF tells the helper to close.  The helper exits by itself when
  TR quits (it watches TR's process id). }

INTERFACE

USES Radio;

VAR
    BigQSONumbers: BOOLEAN;  { Set by BIG QSO NUMBERS / Ctrl-J }
    BigQSOText: ARRAY [RadioOne..RadioTwo] OF STRING [20];  { Set by the TBSIQ QSO number display }

PROCEDURE BigQSOUpdate;  { Call often - writes the files only when something changed }

IMPLEMENTATION

USES SysUtils, Unix, BaseUnix;

VAR
    Written: ARRAY [RadioOne..RadioTwo] OF STRING [20];
    HelperStarted: BOOLEAN;



PROCEDURE WriteBigFile (R: RadioType; S: STRING);

VAR F: TEXT;
    Name: STRING;

    BEGIN
    IF R = RadioOne THEN Name := 'BIGQSO1' ELSE Name := 'BIGQSO2';

    {$I-}
    Assign (F, Name + '.TMP');
    Rewrite (F);
    IF IOResult <> 0 THEN Exit;
    WriteLn (F, S);
    Close (F);
    IF IOResult <> 0 THEN Exit;
    {$I+}

    RenameFile (Name + '.TMP', Name + '.TXT');  { the helper never sees a half written file }
    END;



PROCEDURE BigQSOUpdate;

VAR R: RadioType;

    BEGIN
    IF NOT BigQSONumbers THEN
        BEGIN
        IF HelperStarted THEN   { just turned off - close the windows }
            BEGIN
            WriteBigFile (RadioOne, 'OFF');
            WriteBigFile (RadioTwo, 'OFF');
            HelperStarted := False;
            END;
        Exit;
        END;

    IF NOT HelperStarted THEN
        BEGIN
        Written [RadioOne] := '#';   { force both files to be written }
        Written [RadioTwo] := '#';

        fpSystem ('P="$HOME/bin/big-qso-numbers"; [ -x "$P" ] || P=big-qso-numbers; ' +
                  '"$P" ' + IntToStr (fpGetPID) + ' > /dev/null 2>&1 &');

        HelperStarted := True;
        END;

    FOR R := RadioOne TO RadioTwo DO
        IF BigQSOText [R] <> Written [R] THEN
            BEGIN
            WriteBigFile (R, BigQSOText [R]);
            Written [R] := BigQSOText [R];
            END;
    END;



    BEGIN
    BigQSONumbers := False;
    HelperStarted := False;
    BigQSOText [RadioOne] := '';
    BigQSOText [RadioTwo] := '';
    END.
