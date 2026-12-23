' Lanzador de COMET (Windows). Sin ventana de consola.
' 1. Si COMET ya está abierto (o abriéndose), no abre otro: trae su ventana
'    al frente y, si se ha pedido un proyecto (doble clic en un .comet), se
'    lo pasa por el archivo de avisos abrir.txt.
' 2. Si no, muestra al instante la pantalla de carga en una ventana propia
'    (Edge o Chrome en modo aplicación, maximizada) y arranca R con launch.R
'    en el puerto elegido; la pantalla pasa a COMET en cuanto R responde.
Option Explicit
Dim fso, sh, dir, appdata, lockFile, inbox, project, port, browser, url, rscript, env
Dim f, linea, partes, viejoPuerto, edad, cand, c, abierto, k
Set fso = CreateObject("Scripting.FileSystemObject")
Set sh = CreateObject("WScript.Shell")
dir = fso.GetParentFolderName(WScript.ScriptFullName)
appdata = sh.ExpandEnvironmentStrings("%LOCALAPPDATA%") & "\COMET"
If Not fso.FolderExists(appdata) Then fso.CreateFolder appdata
lockFile = appdata & "\instancia.txt"
inbox = appdata & "\abrir.txt"
project = ""
If WScript.Arguments.Count > 0 Then project = WScript.Arguments(0)

' ¿Responde COMET en este puerto?
Function Responde(p)
  Dim http
  Responde = False
  On Error Resume Next
  Set http = CreateObject("MSXML2.ServerXMLHTTP.6.0")
  http.setTimeouts 500, 500, 800, 800
  http.Open "GET", "http://127.0.0.1:" & p & "/comet-www/favicon-32.png", False
  http.Send
  If Err.Number = 0 Then
    If http.Status = 200 Then Responde = True
  End If
  On Error GoTo 0
End Function

' Escribe texto en UTF-8 (rutas con tildes).
Sub EscribirUTF8(ruta, texto)
  Dim st
  Set st = CreateObject("ADODB.Stream")
  st.Type = 2: st.Charset = "utf-8": st.Open
  st.WriteText texto
  st.SaveToFile ruta, 2
  st.Close
End Sub

' 1. ¿Ya está abierto o abriéndose?
If fso.FileExists(lockFile) Then
  Set f = fso.OpenTextFile(lockFile, 1)
  linea = ""
  If Not f.AtEndOfStream Then linea = f.ReadLine
  f.Close
  partes = Split(linea, vbTab)
  If UBound(partes) >= 0 Then
    viejoPuerto = partes(0)
    edad = DateDiff("s", fso.GetFile(lockFile).DateLastModified, Now)
    ' COMET está abriéndose (bloqueo reciente) o responde en su puerto (o en
    ' alguno de los cuatro siguientes). Si no, el bloqueo es de una sesión que
    ' no se cerró bien (p. ej., al apagar el ordenador) y se abre una nueva.
    abierto = (edad < 90)
    If Not abierto And IsNumeric(viejoPuerto) Then
      For k = 0 To 4
        If Not abierto Then abierto = Responde(CStr(CLng(viejoPuerto) + k))
      Next
    End If
    If abierto Then
      If project <> "" Then EscribirUTF8 inbox, project
      sh.AppActivate "COMET"
      WScript.Quit
    End If
  End If
End If

' 2. Nueva instancia: puerto al azar, bloqueo, pantalla de carga y R.
Randomize
port = CStr(47000 + Int(Rnd * 900))
If fso.FileExists(inbox) Then fso.DeleteFile inbox, True
Set f = fso.CreateTextFile(lockFile, True)
f.WriteLine port & vbTab & CStr(Now)
f.Close

browser = ""
cand = Array(sh.ExpandEnvironmentStrings("%ProgramFiles(x86)%") & "\Microsoft\Edge\Application\msedge.exe", _
             sh.ExpandEnvironmentStrings("%ProgramFiles%") & "\Microsoft\Edge\Application\msedge.exe", _
             sh.ExpandEnvironmentStrings("%ProgramFiles%") & "\Google\Chrome\Application\chrome.exe", _
             sh.ExpandEnvironmentStrings("%ProgramFiles(x86)%") & "\Google\Chrome\Application\chrome.exe", _
             sh.ExpandEnvironmentStrings("%LOCALAPPDATA%") & "\Google\Chrome\Application\chrome.exe")
For Each c In cand
  If browser = "" Then
    If fso.FileExists(c) Then browser = c
  End If
Next

Set env = sh.Environment("Process")
env("COMET_PORT") = port
env("COMET_PROJECT") = project
If browser <> "" Then
  url = "file:///" & Replace(dir & "\splash.html", "\", "/") & "?port=" & port
  ' --disable-popup-blocking: esta ventana es solo de COMET y, al abrir un
  ' proyecto con análisis cualitativo, se abre también la de QUALI.
  env("COMET_WINDOW") = "0"
  sh.Run """" & browser & """ --app=""" & url & """ --user-data-dir=""" & appdata & "\ventana"" --no-first-run --no-default-browser-check --start-maximized --disable-popup-blocking", 1, False
  ' Icono de COMET (y no el del navegador) en la barra de tareas.
  If fso.FileExists(dir & "\comet-ventana.exe") Then
    sh.Run """" & dir & "\comet-ventana.exe"" """ & dir & "\comet.ico"" """ & dir & "\COMET.vbs""", 0, False
  End If
Else
  env("COMET_WINDOW") = "1"
End If

rscript = dir & "\R\bin\x64\Rscript.exe"
If Not fso.FileExists(rscript) Then rscript = dir & "\R\bin\Rscript.exe"
sh.Run """" & rscript & """ --vanilla """ & dir & "\launch.R""", 0, False
