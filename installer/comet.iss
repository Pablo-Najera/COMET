; Instalador de COMET para Windows (Inno Setup 6). Lo compila la integración
; continua (.github/workflows/instalador-windows.yaml) con la carpeta
; build\COMET ya preparada: COMET.exe (Electron, installer/app) y, en resources,
; R con todos los paquetes, launch.R, la pantalla de carga y los iconos. Se
; instala para el usuario, sin permisos de administrador, y asocia los
; proyectos .comet.

#ifndef AppVersion
  #define AppVersion "0.0.0"
#endif

[Setup]
AppId={{58510749-92F7-4FAC-9AA3-8A11355069E1}
AppName=COMET
AppVersion={#AppVersion}
AppVerName=COMET {#AppVersion}
AppPublisher=Pablo Nájera
DefaultDirName={localappdata}\Programs\COMET
DefaultGroupName=COMET
DisableProgramGroupPage=yes
PrivilegesRequired=lowest
OutputDir=..\dist
OutputBaseFilename=COMET-{#AppVersion}-windows
SetupIconFile=comet.ico
UninstallDisplayIcon={app}\COMET.exe
Compression=lzma2/max
SolidCompression=yes
WizardStyle=modern
ArchitecturesAllowed=x64compatible
ArchitecturesInstallIn64BitMode=x64compatible
ChangesAssociations=yes
; Si COMET está abierto, se pide cerrarlo antes de instalar.
CloseApplications=yes

[Languages]
Name: "spanish"; MessagesFile: "compiler:Languages\Spanish.isl"
Name: "english"; MessagesFile: "compiler:Default.isl"

[Tasks]
Name: "desktopicon"; Description: "{cm:CreateDesktopIcon}"; GroupDescription: "{cm:AdditionalIcons}"

[InstallDelete]
; Al actualizar, se sustituye todo el programa (hasta la 0.2.2 tenía otra
; estructura, con COMET.vbs y la carpeta R).
Type: filesandordirs; Name: "{app}\R"
Type: filesandordirs; Name: "{app}\resources"
Type: filesandordirs; Name: "{app}\locales"
Type: files; Name: "{app}\COMET.vbs"
Type: files; Name: "{app}\comet-ventana.exe"
Type: files; Name: "{app}\launch.R"
Type: files; Name: "{app}\splash.*"
Type: files; Name: "{app}\favicon.*"
Type: files; Name: "{app}\*.ico"

[Files]
Source: "..\build\COMET\*"; DestDir: "{app}"; Flags: recursesubdirs createallsubdirs ignoreversion

[Registry]
; Proyectos .comet: se abren con COMET con doble clic y tienen su icono.
Root: HKA; Subkey: "Software\Classes\.comet"; ValueType: string; ValueName: ""; ValueData: "COMET.Proyecto"; Flags: uninsdeletevalue
Root: HKA; Subkey: "Software\Classes\COMET.Proyecto"; ValueType: string; ValueName: ""; ValueData: "Proyecto de COMET"; Flags: uninsdeletekey
Root: HKA; Subkey: "Software\Classes\COMET.Proyecto\DefaultIcon"; ValueType: string; ValueName: ""; ValueData: "{app}\resources\comet-proyecto.ico,0"
Root: HKA; Subkey: "Software\Classes\COMET.Proyecto\shell\open\command"; ValueType: string; ValueName: ""; ValueData: """{app}\COMET.exe"" ""%1"""

[Icons]
Name: "{autoprograms}\COMET"; Filename: "{app}\COMET.exe"; WorkingDir: "{app}"; AppUserModelID: "Comillas.COMET"
Name: "{autodesktop}\COMET"; Filename: "{app}\COMET.exe"; WorkingDir: "{app}"; AppUserModelID: "Comillas.COMET"; Tasks: desktopicon

[Run]
Filename: "{app}\COMET.exe"; Description: "{cm:LaunchProgram,COMET}"; Flags: nowait postinstall skipifsilent

[UninstallDelete]
Type: filesandordirs; Name: "{app}"
