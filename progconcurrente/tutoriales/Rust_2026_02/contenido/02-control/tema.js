import { exactamente, caja } from "../../js/verificar.js";

// Piso de ajedrez de 16 × 16: nieve donde x + z es par, piedra donde es impar.
function pisoAjedrez() {
  const lista = [];
  for (let x = 0; x < 16; x++)
    for (let z = 0; z < 16; z++) lista.push([x, 0, z, (x + z) % 2 === 0 ? "Nieve" : "Piedra"]);
  return lista;
}

// Lomas de 10 × 10 para el reto del personaje: columnas de tierra con pasto arriba.
const alturaLoma = (x, z) => 1 + ((x * 3 + z * 5) % 4);

function lomas() {
  const lista = [];
  for (let x = 0; x < 10; x++)
    for (let z = 0; z < 10; z++) {
      const alto = alturaLoma(x, z);
      for (let y = 0; y < alto; y++) lista.push([x, y, z, y === alto - 1 ? "Pasto" : "Tierra"]);
    }
  return lista;
}

// El personaje debe pasar por x = 0..9 en z = 4, parado sobre el suelo.
function caminoSobreElSuelo(salida) {
  const pasos = salida.acciones.filter((a) => a.tipo === "personaje");
  if (pasos.length !== 10) return `El personaje debería moverse 10 veces y se movió ${pasos.length}.`;
  for (const [x, paso] of pasos.entries()) {
    const suelo = alturaLoma(x, 4);
    if (paso.x !== x || paso.z !== 4) return `El paso ${x + 1} debería ir a x = ${x}, z = 4.`;
    if (paso.y !== suelo) return `En x = ${x} el personaje quedó en y = ${paso.y}, pero el suelo está en y = ${suelo}.`;
  }
  return null;
}

export default {
  titulo: "Control de flujo como expresiones",
  minutos: 2,
  nivel: "Básico",

  teoria: [
    {
      titulo: "if, loop y for devuelven valores",
      texto: `
        <p>En Rust casi todo es una expresión. Un <code>if</code> devuelve un valor, así que no hace falta el operador ternario.</p>
        <p>El <code>for</code> recorre rangos: <code>0..16</code> va de 0 a 15 y <code>0..=16</code> incluye el 16. No existe el <code>for (i = 0; i &lt; n; i++)</code> de C.</p>
        <p><code>loop</code> repite para siempre, hasta un <code>break</code>, y puede devolver un valor.</p>`,
      codigo: String.raw`let bloque = if y < NIVEL_MAR {
    Bloque::Agua
} else {
    Bloque::Piedra
};

for x in 0..16 {
    poner_bloque(x, 0, 0, bloque);
}

// Bajar desde el cielo hasta encontrar suelo
let mut y = 100;
let suelo = loop {
    if bloque_en(0, y, 0).is_some() { break y; }
    y -= 1;
};`,
    },
  ],

  retos: [
    {
      id: "fila",
      titulo: "Una fila de 64 bloques",
      enVivo: true,
      archivo: "fila",
      enunciado: `Pon 64 bloques de <b>piedra</b> en fila sobre el eje x, desde (0, 0, 0) hasta (63, 0, 0). Usa un <code>for</code>; no escribas 64 líneas.`,
      pistas: [
        "Un rango en Rust se escribe <code>inicio..fin</code>, y el fin no se incluye.",
        "Recorre x con <code>for x in 0..64 { ... }</code> y llama a <code>poner_bloque</code> dentro del ciclo.",
        "<code>for x in 0..64 { poner_bloque(x, 0, 0, Bloque::Piedra); }</code>",
      ],
      camara: { objetivo: [30, 0, 0], posicion: [-6, 16, 26] },
      verificar: (mundo) => exactamente(mundo, caja([0, 0, 0], [63, 0, 0], "Piedra")),
    },
    {
      id: "muro",
      titulo: "Un muro de ladrillo",
      archivo: "muro",
      enunciado: `Levanta un muro de <b>ladrillo</b> de 16 de largo (x de 0 a 15) y 6 de alto (y de 0 a 5), en z = 0. El código ya pone la fila de abajo.`,
      pistas: [
        "Un muro es una fila repetida a varias alturas.",
        "Pon un <code>for y in 0..6</code> alrededor del <code>for x</code> que ya tienes.",
        "<code>for y in 0..6 { for x in 0..16 { poner_bloque(x, y, 0, Bloque::Ladrillo); } }</code>",
      ],
      camara: { objetivo: [8, 3, 0], posicion: [4, 10, 24] },
      verificar: (mundo) => exactamente(mundo, caja([0, 0, 0], [15, 5, 0], "Ladrillo")),
    },
    {
      id: "piso",
      titulo: "Un piso de ajedrez de 16 × 16",
      archivo: "piso",
      enunciado: `Cubre el suelo con un piso de 16 × 16 (x y z de 0 a 15, y = 0). Donde <code>x + z</code> es par va <b>nieve</b> y donde es impar va <b>piedra</b>. Usa un <code>if</code> que devuelva el bloque.`,
      pistas: [
        "Necesitas dos <code>for</code> anidados, uno para x y otro para z.",
        "Un número es par si <code>n % 2 == 0</code>. El <code>if</code> puede ir a la derecha de un <code>let</code>.",
        "<code>let bloque = if (x + z) % 2 == 0 { Bloque::Nieve } else { Bloque::Piedra };</code>",
      ],
      camara: { objetivo: [8, 0, 8], posicion: [-6, 16, 26] },
      verificar: (mundo) => exactamente(mundo, pisoAjedrez()),
    },
    {
      id: "aterrizar",
      titulo: "El personaje camina sobre las lomas",
      archivo: "aterrizar",
      mundoInicial: lomas(),
      enunciado: `El personaje tiene que cruzar las lomas por z = 4, de x = 0 a x = 9, parado siempre sobre el suelo. Ahora va flotando a la altura 20. Para cada x, usa un <code>loop</code> que baje desde y = 20 hasta encontrar un bloque y devuelva con <code>break</code> la altura donde se puede parar.`,
      pistas: [
        "<code>bloque_en(x, y, z).is_some()</code> es <code>true</code> si en esa posición hay un bloque.",
        "Empieza con <code>let mut y = 20;</code> y dentro del <code>loop</code> baja con <code>y -= 1</code>. Cuando encuentres un bloque, el personaje se para justo encima: <code>y + 1</code>.",
        "<code>let suelo = loop { if bloque_en(x, y, 4).is_some() { break y + 1; } y -= 1; };</code>",
      ],
      camara: { objetivo: [5, 2, 5], posicion: [5, 12, 22] },
      verificar: (mundo, texto, salida) => caminoSobreElSuelo(salida),
    },
  ],
};
