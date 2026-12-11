# Proyecto de Programacion Funcional
Implementacion en Scala de algoritmos secuenciales y paralelos para reconstruir
una cadena de ADN a partir de consultas a un oraculo. El alfabeto utilizado es
`a`, `c`, `g` y `t`.
## Requisitos
- JDK 17 o posterior si se usa SBT 2.x. Scala 2.12 puede compilarse con JDK 8,
  pero la version actual de SBT 2.x requiere JDK 17 o posterior.
- SBT instalado y disponible como comando `sbt` en la terminal.
- Conexion a Internet la primera vez que se compila, para que SBT descargue
  Scala y ScalaMeter.
La version de Scala esta fijada en `build.sbt` a **2.12.20**. El proyecto no
fija una version de SBT; usa una version compatible con el JDK instalado. No se
requieren bibliotecas externas para ejecutar los algoritmos; **ScalaMeter 0.19**
es la unica dependencia adicional y se usa en las pruebas y mediciones.
## Descargar y ejecutar
Desde la carpeta raiz del repositorio:
```shell
sbt clean compile
```
Para compilar tambien el codigo ubicado en `src/test`:
```shell
sbt "Test / compile"
```
El punto de entrada disponible esta en el codigo de pruebas. Para ejecutar sus
pruebas y benchmarks:
```shell
sbt "Test / runMain PruebasUnificadas"
```
El comando anterior ejecuta todas las secciones de `PruebasUnificadas`: incluye
verificaciones funcionales, comparaciones secuenciales/paralelas y benchmarks
con ScalaMeter. Algunas mediciones usan un retardo simulado por consulta y
pueden tardar; sus tiempos dependen del equipo y de la carga del sistema.
Actualmente no hay un programa interactivo ni argumentos de linea de comandos:
los casos y la secuencia de secciones se configuran en ese objeto.
Para abrir la consola de Scala:
```shell
sbt console
```
La consola inicia con el classpath de produccion. Para inspeccionar tambien
clases de prueba se puede iniciar la consola de test:
```shell
sbt "Test / console"
```
## Dependencias
La configuracion de `build.sbt` define:
| Dependencia | Alcance | Uso |
| --- | --- | --- |
| Scala 2.12.20 | Produccion y pruebas | Lenguaje y biblioteca estandar. |
| ScalaMeter 0.19 (`com.storm-enroute`) | Solo pruebas | Framework de benchmarks, declarado como `Test`. |
El paralelismo de colecciones (`.par`) y el `ForkJoinPool` se utilizan con las bibliotecas disponibles en Scala 2.12 y Java; no se agrega una dependencia separada para ellos.
## Estructura del proyecto
```text
.
|-- build.sbt
|-- src
|   |-- main
|   |   `-- scala
|   |       |-- ArbolSufijos
|   |       |   `-- package.scala
|   |       |-- Oraculo
|   |       |   `-- package.scala
|   |       |-- ReconstCadenas
|   |       |   `-- package.scala
|   |       |-- ReconstCadenasPar
|   |       |   `-- package.scala
|   |       `-- common
|   |           `-- package.scala
|   `-- test
|       `-- scala
|           `-- PruebasUnificadas.scala
`-- .gitignore
```
SBT compila `src/main/scala` como codigo de produccion y `src/test/scala` como
codigo de pruebas. Los directorios `target` y archivos generados por IDE/SBT
estan excluidos por `.gitignore`.
## Componentes
- **`Oraculo`** (`src/main/scala/Oraculo/package.scala`): define el alfabeto
  (`alfabeto`), el tipo `Oraculo` (`Seq[Char] => Boolean`) y
  `crearOraculo(delay)(cadena)`. El oraculo indica si una secuencia aparece de
  forma contigua en la cadena objetivo. `delay` simula en milisegundos el costo
  de cada consulta.
- **`ReconstCadenas`** (`src/main/scala/ReconstCadenas/package.scala`): contiene
  las soluciones secuenciales. `reconstruirCadenaIngenuo` enumera todas las
  cadenas de longitud `n`; `reconstruirCadenaMejorado` extiende y filtra
  prefijos aceptados; `reconstruirCadenaTurbo` combina subcadenas por pares;
  `reconstruirCadenaTurboMejorada` poda candidatos usando ventanas; y
  `reconstruirCadenaTurboAcelerada` usa además el arbol de sufijos. Las variantes
  Turbo duplican la longitud en cada paso y estan pensadas para `n = 1` o
  potencias de dos.
- **`ArbolSufijos`** (`src/main/scala/ArbolSufijos/package.scala`): implementa
  un trie inmutable (`Trie`, `Nodo`, `Hoja`) y sus operaciones de insercion,
  consulta y construccion. `arbolDeSufijos` almacena sufijos no vacios para
  acelerar la comprobacion de pertenencia de ventanas.
- **`common`** (`src/main/scala/common/package.scala`): proporciona `task` y
  `parallel`, primitivas de concurrencia construidas sobre un `ForkJoinPool` y
  un planificador de tareas.
- **`ReconstCadenasPar`** (`src/main/scala/ReconstCadenasPar/package.scala`):
  ofrece las versiones paralelas `reconstruirCadenaIngenuoPar`,
  `reconstruirCadenaMejoradoPar`, `reconstruirCadenaTurboPar`,
  `reconstruirCadenaTurboMejoradaPar` y
  `reconstruirCadenaTurboAceleradaPar`. Reciben un `umbral` para decidir cuando
  conviene paralelizar. Algunas combinan paralelismo de tareas con colecciones
  paralelas.
- **`PruebasUnificadas`** (`src/test/scala/PruebasUnificadas.scala`): aplicacion
  de pruebas que define secuencias de ejemplo, comprueba los resultados y mide
  tiempos/consultas. Su `main` ejecuta todas las secciones de forma consecutiva.
## Uso desde Scala
Los algoritmos reciben la longitud objetivo y un oraculo. Por ejemplo, una
invocacion secuencial tiene esta forma:
```scala
import Oraculo._
import ReconstCadenas._
val objetivo = "acgt".toSeq
val oraculo = crearOraculo(0)(objetivo)
val resultado = reconstruirCadenaTurbo(objetivo.length, oraculo)
println(resultado.mkString)
```
Para una variante paralela se indica tambien el umbral:
```scala
import Oraculo._
import ReconstCadenasPar._
val objetivo = "acgt".toSeq
val oraculo = crearOraculo(0)(objetivo)
val resultado = reconstruirCadenaTurboPar(4)(objetivo.length, oraculo)
println(resultado.mkString)
```
El umbral afecta el punto en que se crean tareas paralelas; no modifica la
cadena objetivo. Para las soluciones Turbo se recomienda usar una longitud que
sea potencia de dos. Las funciones devuelven una secuencia de caracteres; en
casos sin solucion, varias variantes devuelven una secuencia vacia.
## Pruebas y benchmarks
`PruebasUnificadas` contiene comprobaciones con cadenas de varios tamaños y
casos especiales, pruebas de las variantes paralelas con distintos umbrales, y
mediciones Turbo y Turbo Acelerada. ScalaMeter esta registrado como framework
de pruebas y la ejecucion en paralelo de pruebas de SBT esta desactivada para
reducir contencion de CPU durante benchmarks.
Los resultados de rendimiento no son constantes: dependen del hardware, la
version de Java, la carga del equipo y el retardo configurado para el oraculo.
Las comparaciones deben realizarse en las mismas condiciones.
