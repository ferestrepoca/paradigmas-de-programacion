import { exactamente } from "../../js/verificar.js";

// Capas del terreno según la altura: lava abajo, luego piedra, tierra y pasto.
function capaEsperada(y) {
  if (y === 0) return "Lava";
  if (y <= 3) return "Piedra";
  if (y <= 5) return "Tierra";
  return "Pasto";
}

function terreno() {
  const lista = [];
  for (let x = 0; x < 8; x++)
    for (let z = 0; z < 8; z++)
      for (let y = 0; y < 7; y++) lista.push([x, y, z, capaEsperada(y)]);
  return lista;
}

export default {
  titulo: "Enums, match y Option",
  minutos: 4,
  nivel: "Intermedio",

  teoria: [
    {
      titulo: "Enums que llevan datos y match que no olvida casos",
      texto: `
        <p>Un <code>enum</code> dice que un valor es una cosa <i>o</i> la otra. Cada variante puede llevar sus propios datos.</p>
        <p><code>match</code> revisa todas las variantes. Si falta una, el programa no compila (E0004). El comodín <code>_</code> cubre lo que sobra.</p>`,
      codigo: String.raw`enum Herramienta {
    Mano,
    Pico { dureza: u8 },
    Pala(u8),
}

fn velocidad(h: Herramienta) -> u8 {
    match h {
        Herramienta::Mano => 1,
        Herramienta::Pico { dureza } if dureza > 3 => 8,
        Herramienta::Pico { .. } => 4,
        Herramienta::Pala(n) => n * 2,
    }
}`,
    },
    {
      titulo: "Option: en Rust no existe null",
      texto: `
        <p>Cuando algo puede no estar, se usa <code>Option&lt;T&gt;</code>: <code>Some(valor)</code> o <code>None</code>. El compilador obliga a revisar los dos casos antes de usar el valor.</p>
        <p><code>bloque_en(x, y, z)</code> devuelve <code>Option&lt;Bloque&gt;</code>: <code>None</code> si hay aire.</p>`,
      codigo: String.raw`match bloque_en(3, 0, 3) {
    Some(Bloque::Agua) => println!("agua"),
    Some(otro) => println!("hay {:?}", otro),
    None => println!("aire"),
}

if let Some(b) = bloque_en(0, 0, 0) {
    println!("en el origen hay {:?}", b);
}

let b = bloque_en(9, 9, 9).unwrap_or(Bloque::Piedra);`,
    },
  ],

  retos: [
    {
      id: "capas",
      titulo: "Terreno por capas y la lava",
      enVivo: true,
      archivo: "capas",
      errorEsperado: "E0004",
      enunciado: `El programa arma un terreno de 8 × 8 por capas según la altura. Alguien agregó <code>Lava</code> al enum y el <code>match</code> dejó de compilar. Arréglalo para que la capa de abajo (y = 0) sea de <b>lava</b>.`,
      pistas: [
        "El error dice qué variante no está cubierta en el <code>match</code>.",
        "Cada variante de <code>Capa</code> necesita su propio brazo en <code>bloque_de</code>.",
        "Agrega el brazo <code>Capa::Lava =&gt; Bloque::Lava,</code>",
      ],
      camara: { objetivo: [4, 3, 4], posicion: [-8, 12, 16] },
      verificar: (mundo) => exactamente(mundo, terreno()),
    },
  ],
};
