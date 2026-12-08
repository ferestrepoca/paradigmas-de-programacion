import { exactamente, caja } from "../../js/verificar.js";

export default {
  titulo: "Primeros pasos con Cargo y variables",
  minutos: 4,
  nivel: "Básico",

  teoria: [
    {
      titulo: "Un proyecto de Cargo",
      texto: `
        <p><code>cargo new mundo</code> crea una carpeta con dos archivos. <code>Cargo.toml</code> tiene el nombre del proyecto, la edición de Rust y las librerías que usa. <code>src/main.rs</code> tiene la función <code>main</code>, donde empieza el programa.</p>
        <p><code>cargo run</code> compila y ejecuta. Mientras se programa conviene <code>cargo check</code>, que solo busca errores y es mucho más rápido.</p>`,
      codigo: String.raw`// mundo/Cargo.toml
//   [package]
//   name = "mundo"
//   edition = "2024"
//   [dependencies]

// mundo/src/main.rs
fn main() {
    println!("¡Hola, mundo de cubos!");
}`,
    },
    {
      titulo: "Variables: inmutables por defecto",
      texto: `
        <p>Con <code>let</code> la variable no se puede cambiar. Para poder cambiarla hay que pedirlo con <code>let mut</code>. Es al revés que en C, Java o Python.</p>
        <p>El tipo casi siempre se deduce solo, pero se puede escribir: <code>i32</code>, <code>u8</code>, <code>f32</code>, <code>bool</code>, <code>usize</code>...</p>
        <p><code>const</code> es un valor fijo que se conoce al compilar. Con <i>shadowing</i> se puede declarar otra variable con el mismo nombre.</p>`,
      codigo: String.raw`const CHUNK: usize = 16;

fn main() {
    let velocidad = 4.0;
    velocidad = 8.0;      // error[E0384]: no es mut

    let mut vida: u8 = 20;
    vida -= 5;            // bien

    let altura = "12";
    let altura: i32 = altura.parse().unwrap(); // shadowing
    println!("vida {vida}, altura {altura}, chunk {CHUNK}");
}`,
    },
  ],

  retos: [
    {
      id: "torre",
      titulo: "Una torre de altura ALTURA",
      enVivo: false,
      archivo: "torre",
      errorEsperado: "E0384",
      enunciado: `El programa quiere levantar una torre de piedra en (0, 0, 0) con <code>ALTURA</code> bloques, pero no compila. Arréglalo. Luego cambia <code>ALTURA</code> y vuelve a ejecutar.`,
      pistas: [
        "Lee el error: el compilador dice qué variable no se puede cambiar.",
        "En Rust una variable solo se puede cambiar si se declaró con <code>mut</code>.",
        "Cambia <code>let y = 0;</code> por <code>let mut y = 0;</code>",
      ],
      camara: { objetivo: [0, 5, 0], posicion: [12, 12, 16] },
      verificar(mundo) {
        const alto = mundo.total;
        if (alto < 2) return "La torre debe tener al menos 2 bloques.";
        return exactamente(mundo, caja([0, 0, 0], [0, alto - 1, 0], "Piedra"));
      },
    },
  ],
};
