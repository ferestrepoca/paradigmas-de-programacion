import { exactamente } from "../../js/verificar.js";

// Escalera de 10 escalones de piedra con un bloque de oro encima de cada uno.
function escalera() {
  const lista = [];
  for (let i = 0; i < 10; i++) {
    lista.push([i, i, 0, "Piedra"]);
    lista.push([i, i + 1, 0, "Oro"]);
  }
  return lista;
}

export default {
  titulo: "Ownership y moves",
  minutos: 5,
  nivel: "Intermedio",

  teoria: [
    {
      titulo: "Cada valor tiene un solo dueño",
      texto: `
        <p>Es lo que más distingue a Rust. Cada valor tiene un dueño. Cuando el dueño sale de su bloque <code>{ }</code>, el valor se libera solo: sin recolector de basura y sin <code>free</code>.</p>
        <p>Al asignar o al pasar un valor a una función, el valor se <b>mueve</b>: el nombre viejo ya no sirve (E0382). Así no hay doble liberación ni uso de memoria ya liberada.</p>
        <p>Los tipos simples como <code>i32</code> o <code>bool</code> son <code>Copy</code>: se copian en vez de moverse.</p>`,
      codigo: String.raw`let inventario_a = vec![Bloque::Oro, Bloque::Piedra];
let inventario_b = inventario_a;   // se mueve
println!("{:?}", inventario_a);    // error[E0382]

let x = 5;
let y = x;                         // i32 es Copy
println!("{x} {y}");               // bien

let copia = inventario_b.clone();  // copia explícita (cuesta)`,
    },
    {
      titulo: "Prestar en vez de entregar",
      texto: `
        <p>Si la función solo necesita leer, se le <b>presta</b> el valor con <code>&amp;</code>. El dueño sigue siendo el mismo y lo puede usar después.</p>
        <p>Un <code>&amp;Vec&lt;T&gt;</code> o un <code>&amp;[T]</code> (slice) no copia nada: es una referencia.</p>`,
      codigo: String.raw`fn guardar(chunk: Vec<Bloque>) { /* se queda con él */ }
fn contar(chunk: &[Bloque]) -> usize { chunk.len() }

fn main() {
    let chunk = vec![Bloque::Tierra; 256];
    println!("{}", contar(&chunk));  // prestado
    guardar(chunk);                  // entregado
    // chunk ya no se puede usar aquí
}`,
    },
  ],

  retos: [
    {
      id: "escalera",
      titulo: "Una escalera con oro",
      enVivo: true,
      archivo: "escalera",
      errorEsperado: "E0382",
      enunciado: `El programa arma una escalera de piedra y después quiere poner un bloque de <b>oro</b> encima de cada escalón, pero no compila: <code>camino</code> se movió a <code>construir</code>. Haz que <code>construir</code> lo pida prestado.`,
      pistas: [
        "El error E0382 dice dónde se movió <code>camino</code> y dónde se usa después.",
        "La función solo lee las posiciones. Puede recibir <code>&amp;Vec&lt;Pos&gt;</code> o <code>&amp;[Pos]</code> en vez de <code>Vec&lt;Pos&gt;</code>.",
        "Cambia la firma a <code>fn construir(posiciones: &amp;[Pos], bloque: Bloque)</code> y llámala con <code>construir(&amp;camino, Bloque::Piedra)</code>.",
      ],
      camara: { objetivo: [5, 5, 0], posicion: [-4, 10, 18] },
      verificar: (mundo) => exactamente(mundo, escalera()),
    },
  ],
};
