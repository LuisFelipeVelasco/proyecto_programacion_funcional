import java.util.concurrent._
import scala.util.DynamicVariable

// ============================================================================
// Paquete common
// ============================================================================
// Provee las primitivas de paralelismo de tareas (`task` y `parallel`)
// apoyadas en un `ForkJoinPool` de Java. Es utilizado por las versiones
// paralelas de los algoritmos en `ReconstCadenasPar`.
// ============================================================================
package object common {

  // Pool global de hilos con estrategia work-stealing para ejecutar tareas.
  val forkJoinPool = new ForkJoinPool

  // --------------------------------------------------------------------------
  // Planificador de tareas (TaskScheduler)
  // --------------------------------------------------------------------------

  // Interfaz abstracta que define como agendar una tarea y ejecutar dos
  // tareas en paralelo.
  abstract class TaskScheduler {
    // Programa una computacion por nombre (`body`) y retorna un ForkJoinTask.
    def schedule[T](body: => T): ForkJoinTask[T]

    // Ejecuta `taskB` de forma asincrona en otro hilo mientras el hilo actual
    // evalua `taskA`; al final sincroniza esperando el resultado de `taskB`.
    def parallel[A, B](taskA: => A, taskB: => B): (A, B) = {
      val right = task {
        taskB
      }
      val left = taskA
      (left, right.join())
    }
  }

  // Implementacion por defecto del planificador sobre `forkJoinPool`.
  class DefaultTaskScheduler extends TaskScheduler {
    def schedule[T](body: => T): ForkJoinTask[T] = {
      val t = new RecursiveTask[T] {
        def compute = body
      }
      // Si el hilo actual ya pertenece al ForkJoinPool, usa `fork()`;
      // en caso contrario, envia la tarea al pool con `execute()`.
      Thread.currentThread match {
        case wt: ForkJoinWorkerThread =>
          t.fork()
        case _ =>
          forkJoinPool.execute(t)
      }
      t
    }
  }

  // Variable dinamica que mantiene el planificador activo por hilo.
  val scheduler =
    new DynamicVariable[TaskScheduler](new DefaultTaskScheduler)

  // --------------------------------------------------------------------------
  // Primitivas publicas de concurrencia
  // --------------------------------------------------------------------------

  // Lanza una tarea asincrona usando el planificador activo.
  def task[T](body: => T): ForkJoinTask[T] = {
    scheduler.value.schedule(body)
  }

  // Ejecuta dos tareas en paralelo y retorna sus resultados como tupla.
  def parallel[A, B](taskA: => A, taskB: => B): (A, B) = {
    scheduler.value.parallel(taskA, taskB)
  }

  // Ejecuta cuatro tareas en paralelo: tres mediante `task` y la cuarta
  // directamente en el hilo actual, sincronizando al final con `join()`.
  def parallel[A, B, C, D](
    taskA: => A,
    taskB: => B,
    taskC: => C,
    taskD: => D
  ): (A, B, C, D) = {
    val ta = task { taskA }
    val tb = task { taskB }
    val tc = task { taskC }
    val td = taskD
    (ta.join(), tb.join(), tc.join(), td)
  }
}
