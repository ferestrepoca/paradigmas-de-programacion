import { exactamente } from "../../js/verificar.js";

const ALTURAS = [3, 5, 2, 6, 4, 7];

// Columnas de piedra en z = 0 con las alturas de ALTURAS, y oro encima de la columna 3.
function columnas() {
  const lista = [];
  ALTURAS.forEach((alto, x) => {
    for (let y = 0; y < alto; y++) lista.push([x, y, 0, "Piedra"]);
  });
  lista.push([3, 6, 0, "Oro"]);
  return lista;
}

export default {
  titulo: "Préstamos (borrowing) y slices",
  minutos: 4,
  nivel: "Intermedio",

  teoria: [
    {
      tipo: "sopa",
      titulo: "Muchos lectores o un solo escritor",
      texto: `
        <p>Una referencia <code>&amp;T</code> deja leer y una <code>&amp;mut T</code> deja cambiar. La regla: puede haber <b>muchas</b> referencias de lectura <b>o una sola</b> de escritura, nunca las dos a la vez.</p>
        <p>Así el compilador descarta lo que en C es un puntero colgante y en Java una <code>ConcurrentModificationException</code>.</p>
        <p>Cada referencia vive hasta su último uso. A eso se le llama <i>lifetime</i>; casi nunca hay que escribirlo.</p>`,
      casos: [
        { boton: "Todos leen", escena: "miran", bien: true, veredicto: "Muchos lectores: compila" },
        { boton: "Uno le echa cilantro", escena: "cambia", bien: true, veredicto: "Un solo escritor: compila" },
        { boton: "Las dos a la vez", escena: "ambos", bien: false, veredicto: "La sopa que leyó ya no es la misma: error E0502" },
      ],
      codigo: String.raw`let mut chunk = vec![Bloque::Tierra; 256];

let a = &chunk;
let b = &chunk;           // dos lectores: bien
println!("{} {}", a.len(), b.len());

let mirado = &chunk[0];   // préstamo de lectura
chunk.push(Bloque::Oro);  // error[E0502]: cambia mientras se lee
println!("{:?}", mirado);

let capa: &[Bloque] = &chunk[0..16]; // slice: pedazo sin copiar`,
    },
  ],

  retos: [
    {
      id: "columnas",
      titulo: "Leer y cambiar a la vez",
      enVivo: false,
      archivo: "columnas",
      errorEsperado: "E0502",
      enunciado: `El programa guarda una referencia a la columna 3 (la más alta), después agrega una columna nueva al <code>Vec</code> y al final quiere usar la referencia para poner <b>oro</b> encima de la columna 3. No compila (E0502). Arréglalo sin cambiar el resultado: seis columnas de piedra de alturas 3, 5, 2, 6, 4 y 7 y un bloque de oro en (3, 6, 0).`,
      pistas: [
        "El error marca dónde empieza el préstamo de lectura, dónde se cambia el <code>Vec</code> y dónde se vuelve a usar la referencia.",
        "No hace falta una referencia: <code>i32</code> es <code>Copy</code>, así que se puede guardar una copia del valor. Otra salida es mover el <code>push</code> después del último uso.",
        "Cambia <code>let alta = &amp;alturas[3];</code> por <code>let alta = alturas[3];</code> y usa <code>alta</code> en vez de <code>*alta</code>.",
      ],
      camara: { objetivo: [3, 3, 0], posicion: [-2, 8, 16] },
      verificar: (mundo) => exactamente(mundo, columnas()),
    },
  ],
};
