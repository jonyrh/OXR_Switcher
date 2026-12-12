program OXR_Switcher;

{$mode objfpc}{$H+}

uses
  Windows, SysUtils, Interfaces, Forms, Unit1, LazUtf8;

{$R *.res}

function HookParentConsole: Boolean;
begin
 Result:= AttachConsole(ATTACH_PARENT_PROCESS);
 if Result then
  begin
   AssignFile(Output, 'CONOUT$');
   Rewrite(Output);

   AssignFile(ErrOutput, 'CONOUT$');
   Rewrite(ErrOutput);

   InOutRes := 0;
  end;
end;

var
  i, n: Integer;
  aDebug: Boolean;
  aHooked: Boolean;

begin
 RequireDerivedFormResource:=True;

 aDemo:=  False;
 aDebug:= False;
 n:= -1;

 if ParamCount>0 then
  begin
   for i:=1 to ParamCount do
    begin
     if UTF8LowerCase(ParamStr(i))='demo'  then aDemo:=  True;
     if UTF8LowerCase(ParamStr(i))='debug' then aDebug:= True;
     n:= StrToIntDef( ParamStr(i).Trim, -1);
    end;
  end;

 OXR_List:= nil;
 SetLength(OXR_List, 0);

 if not aDemo then GetRuntimes
              else GetDemoRuntimes;

 if aDebug then SaveDebugToIniFile;

 if (n>=1) and
    (n<=Length(OXR_List)) and
    (not aDemo) then
  begin
   aHooked:= HookParentConsole;
   ShowCliErrors(aHooked);
   try
    SetActiveOpenXR(n-1);
    if aHooked then writeln('Active runtime set to: ', OXR_List[n-1].oi_name);
    Halt(0);
   except
    on E: Exception do
     begin
      if aHooked then writeln(ErrText('Ошибка: ', 'Error: '), E.Message);
      Halt(1);
     end;
   end;
  end
   else
    begin
  Application.Scaled:=True;
     Application.Initialize;
     Application.CreateForm(TForm1, Form1);
     Application.Run;
    end;
end.

