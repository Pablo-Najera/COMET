#!/usr/bin/env python3
"""Hace que el R copiado dentro de COMET.app funcione desde cualquier carpeta.

El R oficial de CRAN para macOS está pensado para vivir en
/Library/Frameworks/R.framework: sus ejecutables y bibliotecas (y las de los
paquetes compilados) enlazan con rutas absolutas a esa carpeta. Este script:

1. Cambia esas rutas por rutas relativas (@loader_path/...) en todos los
   archivos Mach-O bajo R_HOME (dependencias, identificador y rpath) y los
   vuelve a firmar (firma ad hoc, necesaria en Apple Silicon).
2. Con --scripts, adapta bin/R para que calcule R_HOME a partir de su propia
   ubicación, y los archivos de etc/ para que usen ${R_HOME}.
3. Comprueba que no queda ninguna dependencia fuera de R_HOME salvo las del
   sistema (/usr/lib, /System); si queda alguna, termina con error. Las de
   XQuartz (/opt/X11) solo se avisan: son de los dispositivos X11 y Tcl/Tk,
   que COMET no usa y que R solo carga si se piden.

El identificador propio de cada biblioteca (-id) no se cambia: así, lo que se
enlace después con ellas (p. ej., al compilar COMET) recibe la ruta absoluta,
que este script corrige en la siguiente pasada.

Uso: reubicar.py R_HOME [--scripts]
"""
import os
import re
import subprocess
import sys

FW = re.compile(r"^/Library/Frameworks/R\.framework/(?:Versions/[^/]+/)?Resources/(.*)$")
MAGIC = {b"\xcf\xfa\xed\xfe", b"\xce\xfa\xed\xfe", b"\xca\xfe\xba\xbe", b"\xfe\xed\xfa\xcf"}
SYSTEM = ("/usr/lib/", "/System/", "@loader_path", "@executable_path")


def run(*cmd):
    return subprocess.run(cmd, check=True, capture_output=True, text=True).stdout


def is_macho(path):
    # 0xcafebabe es también la firma de las clases de Java: se descartan, y
    # también lo que otool no reconozca.
    if os.path.islink(path) or not os.path.isfile(path) or path.endswith((".class", ".jar")):
        return False
    with open(path, "rb") as f:
        if f.read(4) not in MAGIC:
            return False
    return subprocess.run(["otool", "-arch", "arm64", "-h", path], capture_output=True).returncode == 0


# Con «-arch arm64», otool da una sola lista aunque el archivo sea universal.
def deps(path):
    out = run("otool", "-arch", "arm64", "-L", path).splitlines()[1:]
    return [l.strip().split(" (compatibility")[0] for l in out if l.strip()]


def own_id(path):
    out = run("otool", "-arch", "arm64", "-D", path).splitlines()[1:]
    return out[0].strip() if out else None


def rpaths(path):
    out = run("otool", "-arch", "arm64", "-l", path).splitlines()
    res = []
    for i, l in enumerate(out):
        if "cmd LC_RPATH" in l:
            for m in out[i + 1:i + 4]:
                m = m.strip()
                if m.startswith("path "):
                    res.append(m[5:].split(" (offset")[0])
    return res


def rel(home, target_rel, path):
    target = os.path.join(home, target_rel)
    return "@loader_path/" + os.path.relpath(target, os.path.dirname(path))


def fix(home, path):
    args = []
    for d in deps(path):
        m = FW.match(d)
        if m:
            args += ["-change", d, rel(home, m.group(1), path)]
    for r in rpaths(path):
        m = FW.match(r.rstrip("/") + "/")
        if m:
            args += ["-rpath", r, rel(home, m.group(1).rstrip("/") or ".", path)]
    if not args:
        return False
    subprocess.run(["install_name_tool", *args, path], check=True, capture_output=True)
    subprocess.run(["codesign", "--force", "--sign", "-", path], check=True, capture_output=True)
    return True


def scripts(home):
    r = os.path.join(home, "bin", "R")
    s = open(r).read()
    s = re.sub(r"^R_HOME_DIR=.*$", 'R_HOME_DIR="$(cd "$(dirname "$0")/.." && pwd -P)"', s, count=1, flags=re.M)
    s = re.sub(r"/Library/Frameworks/R\.framework/(?:Versions/[^/\"' ]+/)?Resources", "${R_HOME_DIR}", s)
    open(r, "w").write(s)
    etc = os.path.join(home, "etc")
    for name in os.listdir(etc):
        p = os.path.join(etc, name)
        if not os.path.isfile(p) or os.path.islink(p):
            continue
        try:
            s = open(p).read()
        except UnicodeDecodeError:
            continue
        ref = "$(R_HOME)" if name.startswith("Makeconf") else "${R_HOME}"
        t = re.sub(r"/Library/Frameworks/R\.framework/(?:Versions/[^/\"' ]+/)?Resources", ref, s)
        if t != s:
            open(p, "w").write(t)


# Enlaces simbólicos absolutos a /Library/Frameworks/R.framework (p. ej., en
# fontconfig): pasan a ser relativos.
def links(home):
    n = 0
    for root, dirs, names in os.walk(home):
        for nm in dirs + names:
            p = os.path.join(root, nm)
            if not os.path.islink(p):
                continue
            t = os.readlink(p)
            m = FW.match(t)
            if m:
                os.remove(p)
                os.symlink(os.path.relpath(os.path.join(home, m.group(1)), os.path.dirname(p)), p)
                n += 1
    return n


def main():
    home = os.path.realpath(sys.argv[1])
    if "--scripts" in sys.argv:
        scripts(home)
        print(f"Enlaces reubicados: {links(home)}")
    n_fixed, files, bad, x11 = 0, 0, [], []
    for root, _, names in os.walk(home):
        for n in names:
            p = os.path.join(root, n)
            if not is_macho(p):
                continue
            files += 1
            n_fixed += fix(home, p)
            for d in deps(p)[1 if own_id(p) else 0:]:
                if d.startswith("/opt/X11/"):
                    x11.append(os.path.relpath(p, home))
                elif not d.startswith(SYSTEM) and not d.startswith("@rpath/"):
                    bad.append(f"{os.path.relpath(p, home)}: {d}")
            for r in rpaths(p):
                if not r.startswith(SYSTEM):
                    bad.append(f"{os.path.relpath(p, home)}: rpath {r}")
    print(f"Mach-O: {files}; reubicados: {n_fixed}")
    if x11:
        print("Usan XQuartz (no se cargan en COMET): " + ", ".join(sorted(set(x11))))
    if bad:
        print("Dependencias fuera de R_HOME:")
        print("\n".join(sorted(set(bad))))
        sys.exit(1)


if __name__ == "__main__":
    main()
