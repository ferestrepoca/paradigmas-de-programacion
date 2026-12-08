import { exactamente } from "../../js/verificar.js";

const RADIO = 6;

// Esfera de nieve con centro (8, 6, 8): las posiciones a distancia <= RADIO.
function esfera() {
  const lista = [];
  for (let x = 0; x <= 16; x++)
    for (let y = 0; y <= 12; y++)
      for (let z = 0; z <= 16; z++) {
        const d2 = (x - 8) ** 2 + (y - 6) ** 2 + (z - 8) ** 2;
        if (d2 <= RADIO * RADIO) lista.push([x, y, z, "Nieve"]);
      }
  return lista;
}

export default {
  titulo: "Closures e iteradores",
  minutos: 3,
  nivel: "Avanzado",

  teoria: [
    {
      titulo: "Closures e iteradores",
      texto: `
        <p>Una <b>closure</b> es una función sin nombre que puede usar las variables de alrededor: <code>|b| b == objetivo</code>.</p>
        <p>Los <b>iteradores</b> encadenan pasos como <code>filter</code>, <code>map</code>, <code>count</code>, <code>sum</code>, <code>find</code> y <code>collect</code>. Se parecen a las comprensiones de Python o a los streams de Java, pero el compilador los deja tan rápidos como un <code>for</code> escrito a mano.</p>`,
      codigo: String.raw`let chunk: Vec<Bloque> = generar_chunk();

let piedras = chunk.iter()
    .filter(|b| **b == Bloque::Piedra)
    .count();

let radio = 5.0;
let cerca: Vec<&Animal> = animales.iter()
    .filter(|a| a.distancia(jugador) < radio) // usa radio
    .collect();

let suelo = (0..256).rev().find(|&y| columna[y].es_solido());`,
    },
  ],

  retos: [
    {
      id: "esfera",
      titulo: "Una bola de nieve",
      enVivo: false,
      archivo: "esfera",
      enunciado: `El programa arma la lista de todas las posiciones de una caja de 17 × 13 × 17 y las llena de nieve. Usa <code>filter</code> con una closure para quedarte solo con las que están a distancia <code>RADIO</code> o menos del centro (8, 6, 8), y así formar una esfera. Imprime cuántos bloques tiene.`,
      pistas: [
        "Una posición está dentro de la esfera si <code>dx² + dy² + dz² &lt;= RADIO²</code>, con dx, dy, dz medidos desde el centro.",
        "Antes del <code>collect()</code> agrega <code>.filter(|&amp;(x, y, z)| ...)</code> con esa condición. La closure puede usar <code>centro</code>.",
        "<code>.filter(|&amp;(x, y, z)| (x - cx).pow(2) + (y - cy).pow(2) + (z - cz).pow(2) &lt;= RADIO * RADIO)</code>, con <code>let (cx, cy, cz) = centro;</code> antes.",
      ],
      camara: { objetivo: [8, 5, 8], posicion: [-10, 16, 28] },
      verificar(mundo, salida) {
        const forma = exactamente(mundo, esfera());
        if (forma) return forma;
        if (!salida.includes(`Bloques en la esfera: ${mundo.total}`))
          return `El programa debería imprimir "Bloques en la esfera: ${mundo.total}".`;
        return null;
      },
    },
  ],
};
