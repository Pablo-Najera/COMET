; Instalador de COMET para Windows (Inno Setup 6). Lo compila la integración
; continua (.github/workflows/instalador-windows.yaml) con la carpeta
; build\COMET ya preparada: R con todos los paquetes, launch.R, COMET.vbs,
; pantalla de carga (splash.html y splash.gif) e iconos. Se instala para el
; usuario, sin permisos de administrador, y asocia los proyectos .comet.

#ifndef AppVersion
  #define AppVersion "0.0.0"
#endif
; Entrega del análisis cualitativo ("-cuali.03"): solo en el nombre del archivo.
#ifndef Suffix
  #define Suffix ""
#endif

[Setup]
AppId={{58510749-92F7-4FAC-9AA3-8A11355069E1}
AppName=COMET
AppVersion={#AppVersion}
AppVerName=COMET {#AppVersion}{#Suffix}
AppPublisher=Pablo Nájera
DefaultDirName={localappdata}\Programs\COMET
DefaultGroupName=COMET
DisableProgramGroupPage=yes
PrivilegesRequired=lowest
OutputDir=..\dist
OutputBaseFilename=COMET-{#AppVersion}{#Suffix}-windows
SetupIconFile=comet.ico
UninstallDisplayIcon={app}\comet.ico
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
; Al actualizar, se sustituye el R incluido entero.
Type: filesandordirs; Name: "{app}\R"

[Files]
Source: "..\build\COMET\*"; DestDir: "{app}"; Flags: recursesubdirs createallsubdirs ignoreversion

[Registry]
; Proyectos .comet: se abren con COMET con doble clic y tienen su icono.
Root: HKA; Subkey: "Software\Classes\.comet"; ValueType: string; ValueName: ""; ValueData: "COMET.Proyecto"; Flags: uninsdeletevalue
Root: HKA; Subkey: "Software\Classes\COMET.Proyecto"; ValueType: string; ValueName: ""; ValueData: "Proyecto de COMET"; Flags: uninsdeletekey
Root: HKA; Subkey: "Software\Classes\COMET.Proyecto\DefaultIcon"; ValueType: string; ValueName: ""; ValueData: "{app}\comet-proyecto.ico,0"
Root: HKA; Subkey: "Software\Classes\COMET.Proyecto\shell\open\command"; ValueType: string; ValueName: ""; ValueData: """{sys}\wscript.exe"" ""{app}\COMET.vbs"" ""%1"""

[Icons]
Name: "{autoprograms}\COMET"; Filename: "{sys}\wscript.exe"; Parameters: """{app}\COMET.vbs"""; WorkingDir: "{app}"; IconFilename: "{app}\comet.ico"; AppUserModelID: "Comillas.COMET"
Name: "{autodesktop}\COMET"; Filename: "{sys}\wscript.exe"; Parameters: """{app}\COMET.vbs"""; WorkingDir: "{app}"; IconFilename: "{app}\comet.ico"; AppUserModelID: "Comillas.COMET"; Tasks: desktopicon

[Run]
Filename: "{sys}\wscript.exe"; Parameters: """{app}\COMET.vbs"""; Description: "{cm:LaunchProgram,COMET}"; Flags: nowait postinstall skipifsilent

[UninstallDelete]
Type: filesandordirs; Name: "{app}"
