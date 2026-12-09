' Abre COMET sin ventana de consola: ejecuta launch.R con el R incluido.
Set fso = CreateObject("Scripting.FileSystemObject")
dir = fso.GetParentFolderName(WScript.ScriptFullName)
Set sh = CreateObject("WScript.Shell")
sh.CurrentDirectory = dir
rscript = dir & "\R\bin\x64\Rscript.exe"
If Not fso.FileExists(rscript) Then rscript = dir & "\R\bin\Rscript.exe"
sh.Run """" & rscript & """ --vanilla """ & dir & "\launch.R""", 0, False
