import { exactamente } from "../../js/verificar.js";

// Casa de 5 × 5 desde una esquina: piso y techo de madera, paredes de ladrillo
// de 3 de alto y una puerta de 2 de alto en el medio de la pared de enfrente.
function casa(x0, z0) {
  const lista = [];
  for (let dx = 0; dx < 5; dx++)
    for (let dz = 0; dz < 5; dz++) {
      lista.push([x0 + dx, 0, z0 + dz, "Madera"]);
      lista.push([x0 + dx, 4, z0 + dz, "Madera"]);
      const borde = dx === 0 || dx === 4 || dz === 0 || dz === 4;
      for (let dy = 1; dy < 4 && borde; dy++) {
        const puerta = dx === 2 && dz === 0 && dy < 3;
        if (!puerta) lista.push([x0 + dx, dy, z0 + dz, "Ladrillo"]);
      }
    }
  return lista;
}

export default {
  titulo: "Structs, impl y métodos",
  minutos: 4,
  nivel: "Básico",

  teoria: [
    {
      titulo: "Datos con struct, comportamiento con impl",
      texto: `
        <p>Rust no tiene clases ni herencia. Los datos van en un <code>struct</code> y los métodos en un bloque <code>impl</code>.</p>
        <p>La firma dice qué hace el método: <code>&amp;self</code> solo lee, <code>&amp;mut self</code> cambia el objeto y una función sin <code>self</code>, como <code>Pos::new</code>, es asociada al tipo.</p>
        <p><code>#[derive(...)]</code> le pide al compilador que escriba código común: imprimir con <code>{:?}</code> (Debug), copiar (Clone, Copy) o comparar con <code>==</code> (PartialEq).</p>`,
      codigo: String.raw`#[derive(Debug, Clone, Copy, PartialEq)]
struct Pos { x: i32, y: i32, z: i32 }

impl Pos {
    fn new(x: i32, y: i32, z: i32) -> Pos {
        Pos { x, y, z }
    }
    fn arriba(&self) -> Pos {
        Pos { y: self.y + 1, ..*self }
    }
}

struct Jugador { pos: Pos, vida: u8 }

impl Jugador {
    fn mover(&mut self, dx: i32) { self.pos.x += dx; }
    fn esta_vivo(&self) -> bool { self.vida > 0 }
}`,
    },
  ],

  retos: [
    {
      id: "casas",
      titulo: "Tres casas desde una esquina",
      archivo: "casas",
      enunciado: `La función <code>casa</code> construye una casa de 5 × 5 a partir de una esquina, pero le falta el método <code>Pos::mover</code> (por ahora el programa se detiene en el <code>todo!()</code>). Escríbelo y construye tres casas, con esquinas en (0, 0, 0), (8, 0, 0) y (0, 0, 8).`,
      pistas: [
        "<code>mover</code> recibe <code>&amp;self</code> y devuelve una <code>Pos</code> nueva; no cambia la original.",
        "Arma la nueva posición sumando: <code>Pos { x: self.x + dx, y: ..., z: ... }</code>",
        "En <code>main</code> llama tres veces a <code>casa</code>: <code>casa(Pos::new(8, 0, 0));</code> y <code>casa(Pos::new(0, 0, 8));</code> además de la que ya está.",
      ],
      camara: { objetivo: [6, 2, 6], posicion: [-10, 14, 22] },
      verificar: (mundo) => exactamente(mundo, [...casa(0, 0), ...casa(8, 0), ...casa(0, 8)]),
    },
  ],
};
