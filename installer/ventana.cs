// Icono de la ventana de COMET en la barra de tareas (Windows).
//
// La ventana de COMET es una ventana de Edge o Chrome en modo aplicación, y el
// navegador le pone como icono el de la página (un mapa de bits pequeño, que
// la barra de tareas amplía y pixela). Este pequeño programa, que lanza
// COMET.vbs, busca esa ventana y:
// 1. le da el identificador de aplicación de COMET (el mismo que el acceso
//    directo del menú Inicio), con el icono, el nombre y la orden para volver
//    a abrirla: la barra de tareas la agrupa como «COMET» con el icono del
//    programa, y al anclarla se ancla COMET, no el navegador;
// 2. le pone el icono de COMET al tamaño de la pantalla, y lo repone si el
//    navegador lo cambia (al cargar la página), hasta que se cierra.
// La ventana de QUALI, que abre COMET en el mismo navegador, recibe lo mismo
// con su propio icono (quali.ico, junto al de COMET) y su propio identificador:
// así tiene su botón en la barra de tareas y no el icono pequeño de la página.
// Uso: comet-ventana.exe <icono.ico> <COMET.vbs>
using System;
using System.Runtime.InteropServices;
using System.Text;
using System.Threading;

static class CometVentana {
  const string AppId = "Comillas.COMET";

  delegate bool EnumProc(IntPtr h, IntPtr p);
  [DllImport("user32.dll")] static extern bool EnumWindows(EnumProc cb, IntPtr p);
  [DllImport("user32.dll", CharSet = CharSet.Unicode)] static extern int GetWindowText(IntPtr h, StringBuilder s, int n);
  [DllImport("user32.dll")] static extern bool IsWindowVisible(IntPtr h);
  [DllImport("user32.dll")] static extern bool IsWindow(IntPtr h);
  [DllImport("user32.dll")] static extern uint GetWindowThreadProcessId(IntPtr h, out uint pid);
  [DllImport("user32.dll", CharSet = CharSet.Unicode)] static extern IntPtr LoadImage(IntPtr hi, string name, uint type, int cx, int cy, uint flags);
  [DllImport("user32.dll")] static extern IntPtr SendMessage(IntPtr h, uint msg, IntPtr w, IntPtr l);
  [DllImport("user32.dll")] static extern uint GetDpiForWindow(IntPtr h);
  [DllImport("shell32.dll")] static extern int SHGetPropertyStoreForWindow(IntPtr h, ref Guid iid, [MarshalAs(UnmanagedType.Interface)] out IPropertyStore ps);

  [ComImport, Guid("886D8EEB-8CF2-4446-8D02-CDBA1DBDCF99"), InterfaceType(ComInterfaceType.InterfaceIsIUnknown)]
  interface IPropertyStore {
    int GetCount(out uint c);
    int GetAt(uint i, out PropertyKey k);
    int GetValue(ref PropertyKey k, out PropVariant v);
    int SetValue(ref PropertyKey k, ref PropVariant v);
    int Commit();
  }
  [StructLayout(LayoutKind.Sequential, Pack = 4)]
  struct PropertyKey { public Guid fmtid; public uint pid; }
  [StructLayout(LayoutKind.Explicit)]
  struct PropVariant { [FieldOffset(0)] public ushort vt; [FieldOffset(8)] public IntPtr p; }

  const uint WM_SETICON = 0x0080, WM_GETICON = 0x007F, IMAGE_ICON = 1, LR_LOADFROMFILE = 0x10;

  static void SetProp(IPropertyStore ps, uint pid, string val) {
    var key = new PropertyKey { fmtid = new Guid("9F4C2855-9F79-4B39-A8D0-E1D42DE1D5F3"), pid = pid };
    var v = new PropVariant { vt = 31, p = Marshal.StringToCoTaskMemUni(val) };   // VT_LPWSTR
    ps.SetValue(ref key, ref v);
    Marshal.FreeCoTaskMem(v.p);
  }

  static string Title(IntPtr h) { var sb = new StringBuilder(512); GetWindowText(h, sb, sb.Capacity); return sb.ToString(); }

  // Ventana visible del navegador cuyo título contiene «COMET» (la pantalla de
  // carga y COMET se llaman «COMET», o «proyecto — COMET»).
  static IntPtr Find() {
    IntPtr found = IntPtr.Zero;
    EnumWindows((h, p) => {
      if (!IsWindowVisible(h)) return true;
      string t = Title(h);
      if (t != "COMET" && !t.EndsWith("— COMET")) return true;
      uint pid; GetWindowThreadProcessId(h, out pid);
      try {
        string name = System.Diagnostics.Process.GetProcessById((int)pid).ProcessName.ToLowerInvariant();
        if (name == "msedge" || name == "chrome") { found = h; return false; }
      } catch { }
      return true;
    }, IntPtr.Zero);
    return found;
  }

  // Ventana de QUALI del mismo navegador (el perfil de COMET es solo suyo).
  static IntPtr FindQuali(uint browser) {
    IntPtr found = IntPtr.Zero;
    EnumWindows((h, p) => {
      if (!IsWindowVisible(h) || Title(h) != "QUALI") return true;
      uint pid; GetWindowThreadProcessId(h, out pid);
      if (pid == browser) { found = h; return false; }
      return true;
    }, IntPtr.Zero);
    return found;
  }

  static void Identify(IntPtr h, string relaunch, string icon, string name, string id) {
    try {
      Guid iid = new Guid("886D8EEB-8CF2-4446-8D02-CDBA1DBDCF99");
      IPropertyStore ps;
      if (SHGetPropertyStoreForWindow(h, ref iid, out ps) == 0) {
        SetProp(ps, 2, relaunch);           // RelaunchCommand
        SetProp(ps, 3, icon + ",0");        // RelaunchIconResource
        SetProp(ps, 4, name);               // RelaunchDisplayNameResource
        SetProp(ps, 5, id);                 // ID
        ps.Commit();
        Marshal.ReleaseComObject(ps);
      }
    } catch { }
  }

  // Icono al tamaño de la pantalla: [grande, pequeño].
  static IntPtr[] Load(IntPtr h, string icon) {
    uint dpi = 96;
    try { dpi = GetDpiForWindow(h); } catch { }
    if (dpi == 0) dpi = 96;
    int b = (int)(32 * dpi / 96), s = (int)(16 * dpi / 96);
    return new[] { LoadImage(IntPtr.Zero, icon, IMAGE_ICON, b, b, LR_LOADFROMFILE), LoadImage(IntPtr.Zero, icon, IMAGE_ICON, s, s, LR_LOADFROMFILE) };
  }
  static void Keep(IntPtr h, IntPtr[] ic) {
    if (ic[0] == IntPtr.Zero || SendMessage(h, WM_GETICON, (IntPtr)1, IntPtr.Zero) == ic[0]) return;
    SendMessage(h, WM_SETICON, (IntPtr)1, ic[0]);
    if (ic[1] != IntPtr.Zero) SendMessage(h, WM_SETICON, IntPtr.Zero, ic[1]);
  }

  [STAThread]
  static void Main(string[] args) {
    if (args.Length < 2) return;
    string icon = args[0];
    string relaunch = "\"" + Environment.GetFolderPath(Environment.SpecialFolder.System) + "\\wscript.exe\" \"" + args[1] + "\"";
    IntPtr h = IntPtr.Zero;
    for (int i = 0; i < 240 && h == IntPtr.Zero; i++) { h = Find(); if (h == IntPtr.Zero) Thread.Sleep(250); }
    if (h == IntPtr.Zero) return;

    Identify(h, relaunch, icon, "COMET", AppId);
    IntPtr[] ic = Load(h, icon), iq = null;
    string qicon = System.IO.Path.Combine(System.IO.Path.GetDirectoryName(icon), "quali.ico");
    uint browser; GetWindowThreadProcessId(h, out browser);
    IntPtr quali = IntPtr.Zero;
    while (IsWindow(h)) {
      Keep(h, ic);
      IntPtr q = FindQuali(browser);
      if (q != IntPtr.Zero) {
        if (q != quali) { quali = q; Identify(q, relaunch, qicon, "QUALI", AppId + ".QUALI"); iq = Load(q, qicon); }
        Keep(q, iq);
      }
      Thread.Sleep(500);
    }
  }
}
