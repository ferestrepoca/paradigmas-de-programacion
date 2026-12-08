import { exactamente } from "../../js/verificar.js";

function torre(x, z, alto) {
  const lista = [];
  for (let y = 0; y < alto; y++) lista.push([x, y, z, "Piedra"]);
  return lista;
}

// Tronco de madera y una copa de hojas de 3 × 3 × 2 encima.
function arbol(x, z, alto) {
  const lista = [];
  for (let y = 0; y < alto; y++) lista.push([x, y, z, "Madera"]);
  for (let y = alto; y < alto + 2; y++)
    for (let dx = -1; dx <= 1; dx++)
      for (let dz = -1; dz <= 1; dz++) lista.push([x + dx, y, z + dz, "Hojas"]);
  return lista;
}

// Pirámide de arena: cada capa es un cuadrado 2 bloques más chico que la de abajo.
function piramide(x, z, lado) {
  const lista = [];
  for (let y = 0; lado - 2 * y > 0; y++)
    for (let i = y; i < lado - y; i++)
      for (let j = y; j < lado - y; j++) lista.push([x + i, y, z + j, "Arena"]);
  return lista;
}

export default {
  titulo: "Traits y genéricos",
  minutos: 3,
  nivel: "Avanzado",

  teoria: [
    {
      titulo: "Traits: comportamiento compartido sin herencia",
      texto: `
        <p>Un <code>trait</code> es una lista de métodos que un tipo promete tener, parecido a una interfaz de Java. Puede traer métodos ya hechos que cada tipo puede cambiar.</p>
        <p>Con genéricos (<code>fn romper&lt;T: Solido&gt;(b: &amp;T)</code>) el compilador genera una versión por tipo: no cuesta nada al correr. Con <code>Box&lt;dyn Trait&gt;</code> se guardan tipos distintos en la misma lista.</p>
        <p>Si falta un método del trait, no compila (E0046).</p>`,
      codigo: String.raw`trait Solido {
    fn dureza(&self) -> u8;
    fn nombre(&self) -> String { "bloque".to_string() }
}

struct Piedra;
impl Solido for Piedra {
    fn dureza(&self) -> u8 { 5 }
    fn nombre(&self) -> String { "piedra".to_string() }
}

fn tiempo_para_romper<T: Solido>(b: &T) -> u8 {
    b.dureza() * 2
}

let cosas: Vec<Box<dyn Solido>> = vec![Box::new(Piedra)];`,
    },
  ],

  retos: [
    {
      id: "estructuras",
      titulo: "Torre, árbol y pirámide",
      enVivo: false,
      archivo: "estructuras",
      errorEsperado: "E0046",
      enunciado: `<code>Torre</code> y <code>Arbol</code> ya implementan el trait <code>Estructura</code>, y <code>main</code> los construye a todos desde una lista de <code>Box&lt;dyn Estructura&gt;</code>. Falta <code>Piramide</code>: implementa <code>construir</code> para que haga una pirámide de arena de lado <code>lado</code> (cada capa 2 bloques más chica que la de abajo, hasta que no quede nada).`,
      pistas: [
        "El error E0046 dice qué método del trait falta en <code>impl Estructura for Piramide</code>.",
        "Recorre las capas con <code>y</code> mientras <code>self.lado - 2 * y &gt; 0</code>. La capa <code>y</code> va de <code>y</code> a <code>self.lado - y</code> (sin incluir) en los dos ejes.",
        "<code>let mut y = 0; while self.lado - 2 * y &gt; 0 { for i in y..self.lado - y { for j in y..self.lado - y { poner_bloque(x + i, y, z + j, Bloque::Arena); } } y += 1; }</code>",
      ],
      camara: { objetivo: [12, 3, 3], posicion: [4, 14, 26] },
      verificar: (mundo) => exactamente(mundo, [...torre(0, 3, 6), ...arbol(9, 3, 5), ...piramide(16, 0, 7)]),
    },
  ],
};
