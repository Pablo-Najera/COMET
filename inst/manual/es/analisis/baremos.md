# Baremos

El análisis **Baremos** (menú Psicometría) construye la tabla de equivalencias entre las puntuaciones directas observadas y las puntuaciones derivadas (percentiles, *z*, *T*, CI, eneatipos y decatipos), para puntuaciones ya calculadas o para la suma de unos ítems, con un baremo por grupo si se separa.

## Variables

- **Puntuaciones:** puntuaciones ya calculadas (por ejemplo, la total de una prueba).
- **Ítems:** alternativa a las puntuaciones; se bareman la suma de los ítems y, si se definen subescalas, la de cada una. Los ítems inversos se invierten como en el [análisis de ítems](#cap-items).
- **Separar por:** un baremo por cada categoría.

## Cálculo

- **Percentil:** rango percentil del punto medio, 100 (*F*~menores~ + *f*/2)/*n*, redondeado y limitado a 1–99.
- **Puntuaciones típicas lineales:** *z* = (*X* − *M*)/*DT* (con *n* − 1). **Normalizadas:** *z* = Φ⁻¹(rango percentil/100), con el rango sin redondear.
- ***T*** = 50 + 10*z*; **CI** = 100 + 15*z*; **eneatipos** (equivalen a los estaninos) = 2*z* + 5, de 1 a 9; **decatipos** = 2*z* + 5,5, de 1 a 10, redondeados.

## Opciones

<!-- comet:opciones norms -->

## Resultados

### Ejemplo

Baremo de la escala de ansiedad (suma de `ans1`–`ans6`), por sexo:

<!-- comet:resultado {"analysis": "norms", "options": {"items": ["ans1", "ans2", "ans3", "ans4", "ans5", "ans6"], "group": ["sexo"]}} -->

Cada fila es una puntuación directa observada en el grupo normativo, con sus puntuaciones derivadas.
