// La isla completa tiene 9451 bloques; el programa cuenta 9520 porque algunos
// reemplazan a otros (por ejemplo, el agua del lago al pasto).
const BLOQUES = 9451;
const PUESTOS = 9520;

export default {
  titulo: "Ejercicio con premio",

  teoria: [
    {
      tipo: "galeria",
      titulo: "Ejercicio con premio",
      imagenes: ["fotos/premio1.jpg", "fotos/premio2.jpg", "fotos/premio3.jpg", "fotos/premio4.jpg"],
    },
  ],

  retos: [
    {
      id: "isla",
      titulo: "La isla flotante",
      archivo: "isla",
      conApoyo: true,
      sinSolucion: true, // tiene premio, así que la solución no se publica
      errorEsperado: "E0004",
      enunciado: `Este programa construye una isla flotante, con casa y noche de velitas, usando cuatro hilos, pero tiene <b>5 errores</b>. Corrígelos hasta que aparezca completa. Ojo: uno de ellos no impide que el programa compile.`,
      // Cada pista se escribe como comentario encima de la línea que contiene "linea".
      pistasEnCodigo: [
        { linea: "bloques = 0", texto: "aquí hay un error.\nRepasa variables (diapositiva 14)." },
        { linea: "match parte", texto: "a esta parte le falta algo.\nRepasa enums y match (diapositiva 23)." },
        { linea: "fn construir", texto: "aquí y donde se usa hay un error.\nRepasa dueños y préstamos (diapositivas 26 y 27)." },
        { linea: "thread::spawn", texto: "antes de crear el hilo falta algo.\nRepasa cómo compartir datos (diapositiva 39)." },
        { linea: "for hilo", texto: "dentro de este ciclo falta algo.\nRepasa los hilos (diapositiva 38)." },
      ],
      noche: true,
      velocidad: 85,
      camara: { objetivo: [30, 25, 30], posicion: [80, 43, 72] },
      verificar(mundo, texto) {
        const faltan = BLOQUES - mundo.total;
        if (faltan > 0) return `El programa corre, pero a la isla le faltan ${faltan} bloques.`;
        if (faltan < 0) return "La isla tiene bloques de más.";
        const hilos = new Set(mundo.lista().map((b) => b.hilo).filter((h) => h > 0));
        if (hilos.size < 4) return "Las cuatro partes de la isla las deben construir cuatro hilos distintos.";
        if (!texto.includes(`Bloques puestos: ${PUESTOS}`)) return "La isla está completa, pero el conteo de bloques no es correcto.";
        if (!mundo.personaje) return "Falta que el personaje camine hasta la casa.";
        return null;
      },
    },
  ],
};
