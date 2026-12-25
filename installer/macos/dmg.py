# Imagen .dmg de COMET (dmgbuild): COMET.app, el acceso a Aplicaciones y el
# fondo con las instrucciones (fondo.svg, pasado a fondo.png y fondo@2x.png).
import os

app = defines["app"]
format = "ULMO"
filesystem = "APFS"
files = [app]
symlinks = {"Applications": "/Applications"}
icon = defines["icono"]
background = os.path.join(defines["dir"], "fondo.png")
window_rect = ((200, 160), (660, 440))
default_view = "icon-view"
show_status_bar = show_tab_view = show_toolbar = show_pathbar = show_sidebar = False
icon_size = 112
text_size = 13
icon_locations = {os.path.basename(app): (175, 170), "Applications": (485, 170)}
