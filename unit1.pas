unit Unit1;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, ComboEx, StdCtrls, LazUTF8, lclintf, Registry, Windows,
  fpJSON, StrUtils, IniFiles,
  uDarkStyle, uDarkStyleParams, uWin32WidgetSetDark, uDarkStyleSchemes, uMetaDarkStyle;

type

  TOXR_Item = record
    oi_active: Boolean;
    oi_json32,
    oi_json64,
    oi_dll32,
    oi_dll64,
    oi_name: String;
    oi_icon: Integer;
  end;

  TAvailableRuntimes = array of TOXR_Item;

  { TForm1 }

  TForm1 = class(TForm)
    ComboBoxEx1: TComboBoxEx;
    ImageList1: TImageList;
    Label1: TLabel;
    procedure ComboBoxEx1Change(Sender: TObject);
    procedure FormCreate(Sender: TObject);
    procedure WMSysCommand(var Msg: TWMSysCommand); message WM_SYSCOMMAND;
  private

  public

  end;

const
  app_version = 'OXR_Switcher v.2026.12.12.12';
  app_copy    = '(c) Jony Rh, 2026';
  app_url     = 'http://www.jonyrh.ru';

  icon_oculus    = 0;
  icon_steam     = 1;
  icon_vd        = 2;
  icon_wmr       = 3;
  icon_vive      = 4;
  icon_varjo     = 5;
  icon_meta      = 6;
  icon_pimax     = 7;
  icon_monado    = 8;
  icon_unknown   = 9;
  icon_not_found = 10;

  SC_MyMenuVersion = WM_USER + 1;
  SC_MyMenuCopy    = WM_USER + 2;
  SC_MyMenuURL     = WM_USER + 3;

var
  Form1: TForm1;

  OXR_List: TAvailableRuntimes;

  aDemo: Boolean;

  PendingErrors: String;

procedure AddParseRuntimeFromJSON(const aRuntimeJsonFile, aActiveRuntime: String; a64bit: Boolean);
function  ErrText(const aRu, aEn: String): String;
procedure GetDemoRuntimes;
procedure GetRuntimes;
procedure SaveDebugToIniFile;
procedure SetActiveOpenXR(const idXR: Integer);
procedure SortArrayRuntimesAndSetBits;
procedure ShowCliErrors(aHooked: Boolean);


implementation

{$R *.lfm}

function IsRussianUI: Boolean;
var
 i: Integer;
 s: String;
begin
 Result:= PRIMARYLANGID(GetSystemDefaultLangID) = LANG_RUSSIAN;
 for i:=1 to ParamCount do
  begin
   s:= UTF8LowerCase(ParamStr(i));
   if s='en' then Result:= False;
   if s='ru' then Result:= True;
  end;
end;

function ErrText(const aRu, aEn: String): String;
begin
  if IsRussianUI then
    Result:= aRu
  else
    Result:= aEn;
end;

procedure ReportError(const aWhere, aMessage: String);
begin
  if PendingErrors<>'' then PendingErrors:= PendingErrors + sLineBreak;
  PendingErrors:= PendingErrors + aWhere+': '+aMessage;
end;

procedure ShowPendingErrors;
begin
  if PendingErrors<>'' then
   begin
    MessageDlg(ErrText('OXR_Switcher обнаружил ошибки:', 'OXR_Switcher encountered errors:')+sLineBreak+sLineBreak+PendingErrors,
               mtError, [mbOK], 0);
    PendingErrors:= '';
   end;
end;

procedure ShowCliErrors(aHooked: Boolean);
begin
  if PendingErrors='' then Exit;
  if aHooked then
   begin
    writeln(ErrText('Ошибки сканирования:', 'Scan errors:'));
    writeln(PendingErrors);
   end
  else
   begin
    Application.Initialize;
    MessageDlg(ErrText('OXR_Switcher обнаружил ошибки:', 'OXR_Switcher encountered errors:')+sLineBreak+sLineBreak+PendingErrors,
               mtError, [mbOK], 0);
   end;
  PendingErrors:= '';
end;

procedure TForm1.WMSysCommand(var Msg: TWMSysCommand);
begin
  if Msg.CmdType = SC_MyMenuURL then OpenURL(app_url)
  else
    inherited;
end;

procedure SetDarkStyle;
var
 i: Integer;
 aForceDark, aForceLight: Boolean;
begin
 aForceDark:= False;
 aForceLight:= False;
 for i:=1 to ParamCount do
  begin
   if UTF8LowerCase(ParamStr(i))='dark' then aForceDark:= True;
   if (UTF8LowerCase(ParamStr(i))='light') or (UTF8LowerCase(ParamStr(i))='white') then
    aForceLight:= True;
  end;
 try
  if aForceDark then
   begin
    uDarkStyleParams.PreferredAppMode:= pamForceDark;
    uDarkStyle.InitDarkMode;
    uDarkStyleParams.IsDarkModeEnabled:= True;
    uWin32WidgetSetDark.Initialize(DefaultDark);
    uWin32WidgetSetDark.ApplyDarkStyle;
   end
  else
   if aForceLight then
    begin
     uDarkStyleParams.PreferredAppMode:= pamForceLight;
     uDarkStyleParams.IsDarkModeEnabled:= False;
    end
   else
    if not IsDarkModeEnabled then
     begin
      uDarkStyleParams.PreferredAppMode:=pamAllowDark;
      uMetaDarkStyle.ApplyMetaDarkStyle(DefaultDark);
     end;
  except
   on E: Exception do ReportError(ErrText('Инициализация тёмной темы', 'Dark style init'), E.Message);
  end;
end;

procedure GetDemoRuntimes;
begin
 SetLength(OXR_List, 11);

 OXR_List[0].oi_name:='Oculus OpenXR (x32/x64)';
 OXR_List[0].oi_icon:= icon_oculus;
 OXR_List[1].oi_name:='SteamVR (x64)';
 OXR_List[1].oi_icon:= icon_steam;
 OXR_List[1].oi_active:= True;
 OXR_List[2].oi_name:='VirtualDesktopXR (Bundled) (x32/x64)';
 OXR_List[2].oi_icon:= icon_vd;
 OXR_List[3].oi_name:='Windows Mixed Reality (x32/x64)';
 OXR_List[3].oi_icon:= icon_wmr;
 OXR_List[4].oi_name:='Vive Runtime (x32/x64)';
 OXR_List[4].oi_icon:= icon_vive;
 OXR_List[5].oi_name:='Varjo OpenXR (x32/x64)';
 OXR_List[5].oi_icon:= icon_varjo;
 OXR_List[6].oi_name:='Meta OpenXR (x32/x64)';
 OXR_List[6].oi_icon:= icon_meta;
 OXR_List[7].oi_name:='Pimax XR (x64)';
 OXR_List[7].oi_icon:= icon_pimax;
 OXR_List[8].oi_name:='Monado XR Runtime (x64)';
 OXR_List[8].oi_icon:= icon_monado;
 OXR_List[9].oi_name:= ErrText('Неизвестный OpenXR (x32)', 'Unknown OpenXR (x32)');
 OXR_List[9].oi_icon:= icon_unknown;
 OXR_List[10].oi_name:= ErrText('OpenXR рантайм не найден', 'OpenXR runtime not found');
 OXR_List[10].oi_icon:= icon_not_found;

 SortArrayRuntimesAndSetBits;
end;

procedure SetActiveOpenXR(const idXR: Integer);
var
 Registry: TRegistry;
 aKey: String;
begin
 if aDemo then Exit;
 if (idXR<0) or (idXR>=Length(OXR_List)) then Exit;

 Registry:= TRegistry.Create;
  try
   Registry.RootKey:= HKEY_LOCAL_MACHINE;

   // x64
   aKey:= 'Software\Khronos\OpenXR\1';
   if Registry.OpenKey(aKey, False) then
    begin
     Registry.WriteExpandString('ActiveRuntime', OXR_List[idXR].oi_json64);
     Registry.CloseKey;
    end
   else
    if Registry.OpenKeyReadOnly(aKey) then
     begin
      Registry.CloseKey;
      raise ERegistryException.Create(
        ErrText('Отказано в доступе к ключу ', 'Access denied to key ') + aKey +
        ErrText(': для смены ActiveRuntime нужны права администратора.',
                 ': administrator rights are required to change ActiveRuntime.'));
     end;

   // x32
   aKey:= 'Software\WOW6432Node\Khronos\OpenXR\1';
   if Registry.OpenKey(aKey, False) then
    begin
     Registry.WriteExpandString('ActiveRuntime', OXR_List[idXR].oi_json32);
     Registry.CloseKey;
    end
   else
    if Registry.OpenKeyReadOnly(aKey) then
     begin
      Registry.CloseKey;
      raise ERegistryException.Create(
        ErrText('Отказано в доступе к ключу ', 'Access denied to key ') + aKey +
        ErrText(': для смены ActiveRuntime нужны права администратора.',
                 ': administrator rights are required to change ActiveRuntime.'));
     end;
  finally
   Registry.Free;
  end;
end;

procedure SortArrayRuntimesAndSetBits;
var
  tmp: TOXR_Item;
  i, j: Integer;
begin
  if Length(OXR_List)=0 then Exit;

  if not aDemo then
   begin
    for i:=1 to High(OXR_List) do
     begin
      tmp:= OXR_List[i];
      j:= i-1;
      while (j>=0) and (CompareText(OXR_List[j].oi_name, tmp.oi_name) > 0) do
       begin
        OXR_List[j+1]:= OXR_List[j];
        Dec(j);
       end;
      OXR_List[j+1]:= tmp;
     end;

    for i:=0 to Length(OXR_List)-1 do
     begin
           if OXR_List[i].oi_json32.IsEmpty and (not OXR_List[i].oi_json64.IsEmpty) then
            OXR_List[i].oi_name:= OXR_List[i].oi_name + ' (x64)'
      else if (not OXR_List[i].oi_json32.IsEmpty) and OXR_List[i].oi_json64.IsEmpty then
            OXR_List[i].oi_name:= OXR_List[i].oi_name + ' (x32)'
      else if (not OXR_List[i].oi_json32.IsEmpty) and (not OXR_List[i].oi_json64.IsEmpty) then
            OXR_List[i].oi_name:= OXR_List[i].oi_name + ' (x32/x64)';
     end;
   end;

  for i:=0 to Length(OXR_List)-1 do
    OXR_List[i].oi_name:= (i+1).ToString + ' - ' + OXR_List[i].oi_name;
end;

procedure AddParseRuntimeFromJSON(const aRuntimeJsonFile, aActiveRuntime: String; a64bit: Boolean);
var
  aSL: TStringList;
  jsonData,
  aNode: TJSONData;
  aName,
  aDll: String;
  i: Integer;
  aFind: Boolean;
begin
 if (aRuntimeJsonFile.IsEmpty) or
    (not FileExists(aRuntimeJsonFile)) then Exit;

 aName:='';
 aDll:='';
 jsonData:= nil;

 aSL:= TStringList.Create;

  try
   try
    aSL.LoadFromFile(aRuntimeJsonFile, TEncoding.UTF8);
    jsonData:= GetJSON(aSL.Text, True);
    aNode:= jsonData.FindPath('runtime.name');
    if aNode<>nil then aName:= Trim(aNode.AsString);
    aNode:= jsonData.FindPath('runtime.library_path');
    if aNode<>nil then aDll:= Trim(aNode.AsString);
   except
    on E: Exception do
     begin
      aName:='';
      aDll:='';
      ReportError(ErrText('Разбор JSON: ', 'JSON parse: ')+aRuntimeJsonFile, E.Message);
     end;
   end;
  finally
   if jsonData<>nil then jsonData.Free;
   aSL.Free;
  end;

  if (aName.IsEmpty) and (aDll.IsEmpty) then Exit;

  if aName.IsEmpty then aName:= aRuntimeJsonFile;

  aName:= UTF8StringReplace(aName, '[', '(', [rfReplaceAll]).Trim;
  aName:= UTF8StringReplace(aName, ']', ')', [rfReplaceAll]).Trim;

  aDll:= UTF8StringReplace(aDll, '/', DirectorySeparator, [rfReplaceAll]).Trim;

  if UTF8Copy(aDll, 1, 2)=('.'+DirectorySeparator)
   then aDll:= UTF8Copy(aDll, 3, UTF8Length(aDll)).Trim;

  if not FileExists(aDll) then aDll:= ExtractFilePath(aRuntimeJsonFile) + aDll;

  if FileExists(aDll) then
   begin
    aFind:= False;

    for i:=0 to Length(OXR_List)-1 do
     begin
      if OXR_List[i].oi_name=aName then
       begin
        aFind:= True;
        Break;
       end;
     end;

    if not aFind then
     begin
      SetLength(OXR_List, Length(OXR_List)+1);

      OXR_List[Length(OXR_List)-1].oi_name:=   aName;
      OXR_List[Length(OXR_List)-1].oi_active:= False;

      if a64bit then OXR_List[Length(OXR_List)-1].oi_json64:= aRuntimeJsonFile
                else OXR_List[Length(OXR_List)-1].oi_json32:= aRuntimeJsonFile;

      OXR_List[Length(OXR_List)-1].oi_dll64:='';
      OXR_List[Length(OXR_List)-1].oi_dll32:='';

      if a64bit then OXR_List[Length(OXR_List)-1].oi_dll64:= aDll
                else OXR_List[Length(OXR_List)-1].oi_dll32:= aDll;

      if CompareText(aActiveRuntime, aRuntimeJsonFile)=0 then OXR_List[Length(OXR_List)-1].oi_active:= True;

      aName:= UTF8LowerCase(aName);

           if ContainsText( aName, 'oculus' )  then OXR_List[Length(OXR_List)-1].oi_icon:= icon_oculus
      else if ContainsText( aName, 'meta'   )  then OXR_List[Length(OXR_List)-1].oi_icon:= icon_meta
      else if ContainsText( aName, 'steam'  )  then OXR_List[Length(OXR_List)-1].oi_icon:= icon_steam
      else if (ContainsText(aName, 'virtual')) and
              (ContainsText(aName, 'desktop')) then OXR_List[Length(OXR_List)-1].oi_icon:= icon_vd
      else if (ContainsText(aName, 'mixed'  )) and
              (ContainsText(aName, 'reality')) then OXR_List[Length(OXR_List)-1].oi_icon:= icon_wmr
      else if ContainsText( aName, 'vive'   )  then OXR_List[Length(OXR_List)-1].oi_icon:= icon_vive
      else if ContainsText( aName, 'varjo'  )  then OXR_List[Length(OXR_List)-1].oi_icon:= icon_varjo
      else if ContainsText( aName, 'pimax'  )  then OXR_List[Length(OXR_List)-1].oi_icon:= icon_pimax
      else if ContainsText( aName, 'monado' )  then OXR_List[Length(OXR_List)-1].oi_icon:= icon_monado
      else OXR_List[Length(OXR_List)-1].oi_icon:= icon_unknown;
     end
      else
       begin
        if a64bit then
         begin
          OXR_List[i].oi_json64:= aRuntimeJsonFile;
          OXR_List[i].oi_dll64:= aDll;
         end
           else
            begin
             OXR_List[i].oi_json32:= aRuntimeJsonFile;
             OXR_List[i].oi_dll32:= aDll;
            end;
       end;
   end;
end;

procedure SaveDebugToIniFile;
var
 ini: TIniFile;
 i: Integer;
 fn: String;
begin
 fn:= ChangeFileExt(ParamStr(0), '.ini');

 try
  if FileExists(fn) then SysUtils.DeleteFile(fn);
 except
  on E: Exception do ReportError(ErrText('Удаление старого ini-файла', 'Delete old ini'), E.Message);
 end;

 try
  ini:= TIniFile.Create(fn);
  try
   for i:=0 to Length(OXR_List)-1 do
    begin
     ini.WriteInteger(OXR_List[i].oi_name, 'active', OXR_List[i].oi_active.ToInteger);
     ini.WriteInteger(OXR_List[i].oi_name, 'icon',   OXR_List[i].oi_icon);
     ini.WriteString( OXR_List[i].oi_name, 'dll32',  OXR_List[i].oi_dll32);
     ini.WriteString( OXR_List[i].oi_name, 'dll64',  OXR_List[i].oi_dll64);
     ini.WriteString( OXR_List[i].oi_name, 'json32', OXR_List[i].oi_json32);
     ini.WriteString( OXR_List[i].oi_name, 'json64', OXR_List[i].oi_json64);
    end;
  finally
   ini.Free;
  end;
 except
  on E: Exception do ReportError(ErrText('Debug ini-файл', 'Debug ini file'), E.Message);
 end;
end;

procedure GetRuntimes;
var
 Registry: TRegistry;
 i: Integer;
 aSL: TStringList;
 aActiveRuntime: String;
begin
 aSL:= TStringList.Create;
 aSL.Clear;

 // x64
 aActiveRuntime:= 'none';

 Registry:= TRegistry.Create;
  try
    try
     Registry.RootKey:= HKEY_LOCAL_MACHINE;

     if Registry.OpenKeyReadOnly('Software\Khronos\OpenXR\1') then aActiveRuntime:= Registry.ReadString('ActiveRuntime').Trim;
     Registry.CloseKey;

     if Registry.OpenKeyReadOnly('Software\Khronos\OpenXR\1\AvailableRuntimes') then Registry.GetValueNames(aSL);
     Registry.CloseKey;
    except
     on E: Exception do ReportError(ErrText('Реестр x64', 'Registry x64'), E.Message);
    end;

   if aActiveRuntime<>'none' then aSL.Add(aActiveRuntime.Trim);

   for i:=0 to aSL.Count-1 do
    AddParseRuntimeFromJSON(aSL[i].Trim, aActiveRuntime, True);

  finally
   Registry.Free;
  end;

 aSL.Clear;

 // x32
 aActiveRuntime:= 'none';

 Registry:= TRegistry.Create;
  try
   try
    Registry.RootKey:= HKEY_LOCAL_MACHINE;

    if Registry.OpenKeyReadOnly('Software\WOW6432Node\Khronos\OpenXR\1') then aActiveRuntime:= Registry.ReadString('ActiveRuntime').Trim;
    Registry.CloseKey;

    if Registry.OpenKeyReadOnly('Software\WOW6432Node\Khronos\OpenXR\1\AvailableRuntimes') then Registry.GetValueNames(aSL);
    Registry.CloseKey;
   except
    on E: Exception do ReportError(ErrText('Реестр x32', 'Registry x32'), E.Message);
   end;

   if aActiveRuntime<>'none' then aSL.Add(aActiveRuntime.Trim);

   for i:=0 to aSL.Count-1 do
    AddParseRuntimeFromJSON(aSL[i].Trim, aActiveRuntime, False);

  finally
   Registry.Free;
  end;

 aSL.Free;

 SortArrayRuntimesAndSetBits;
end;

{ TForm1 }

procedure TForm1.FormCreate(Sender: TObject);
var
 i: Integer;
 hSysMenu: HMENU;
begin
 hSysMenu:= GetSystemMenu(Handle, FALSE);
 AppendMenu(hSysMenu, MF_SEPARATOR, 0, '');
 AppendMenu(hSysMenu, MF_STRING, SC_MyMenuVersion, app_version);
 AppendMenu(hSysMenu, MF_STRING, SC_MyMenuCopy,    app_copy);
 AppendMenu(hSysMenu, MF_STRING, SC_MyMenuURL,     app_url);

 ComboBoxEx1.ItemsEx.Clear;

 if aDemo then
  begin
   Application.Title:= Application.Title + ErrText(' - ДЕМО', ' - DEMO');
   Self.Caption:= Application.Title;
  end;

  for i:=0 to Length(OXR_List)-1 do
   begin
    ComboBoxEx1.ItemsEx.AddItem(OXR_List[i].oi_name, OXR_List[i].oi_icon);
    if OXR_List[i].oi_active then ComboBoxEx1.ItemIndex:=i;
   end;

 if Length(OXR_List)=0 then
  ComboBoxEx1.ItemsEx.AddItem(ErrText('OpenXR рантайм не найден', 'OpenXR runtime not found'), icon_not_found);

 i:= Length(OXR_List);
 if i=0 then i:= 1;
 ComboBoxEx1.DropDownCount:= i;

 ShowPendingErrors;
end;

procedure TForm1.ComboBoxEx1Change(Sender: TObject);
begin
 if Length(OXR_List)=0 then Exit;

 try
  SetActiveOpenXR(ComboBoxEx1.ItemIndex);
 except
  on E: Exception do
   MessageDlg(ErrText('Не удалось установить активный OpenXR Runtime:', 'Failed to set the active runtime:')+sLineBreak+E.Message,
              mtError, [mbOK], 0);
 end;
end;

initialization

SetDarkStyle;

end.

