export default {
  titulo: "Rust en un juego de verdad",

  teoria: [
    {
      tipo: "barras",
      titulo: "Horizon: un juego de cubos real, reescrito en Rust",
      entrada: `<b>Horizon</b> (playhorizon.dev) es el cliente de Minecraft: Java Edition 26.3 y su lógica de juego reescritos en Rust, un subsistema a la vez.`,
      subtitulo: "Sus mediciones en un portátil ThinkPad T470",
      barras: [
        { grupo: "Cuadros por segundo, en promedio (más es mejor)", nombre: "Horizon", valor: 209, texto: "209", icono: "logos/rust.svg", claro: true, destacada: true },
        { grupo: "Cuadros por segundo, en promedio (más es mejor)", nombre: "Original", valor: 126, texto: "126", icono: "logos/java.svg" },
        { grupo: "Memoria que usa (menos es mejor)", nombre: "Horizon", valor: 0.8, texto: "0,8 GB", icono: "logos/rust.svg", claro: true, destacada: true },
        { grupo: "Memoria que usa (menos es mejor)", nombre: "Original", valor: 2.0, texto: "2,0 GB", icono: "logos/java.svg" },
      ],
      tarjetas: [
        {
          titulo: "Hecho entre más de 400 personas",
          texto: "Es código abierto. Cada parte se compara contra el juego original con pruebas automáticas.",
        },
        {
          titulo: "La mitad de tirones",
          texto: "Por minuto, Horizon se traba la mitad de veces que el original.",
        },
        {
          titulo: "No gana en todo",
          texto: "Cargar terreno nuevo le toma 59,7 s, contra 46,9 s del original.",
        },
      ],
      fuente: "Fuente: playhorizon.dev, benchmarks (diciembre de 2026).",
    },
    {
      titulo: "¿Por qué Rust sirve para algo así?",
      texto: `
        <p>Horizon no explica en su página por qué eligió Rust. Esta es nuestra lectura, con lo que vimos en el tutorial:</p>
        <ul>
          <li>No hay recolector de basura, así que no hay pausas para limpiar memoria en medio del juego. Los tirones de un juego en Java suelen venir de ahí.</li>
          <li>La memoria se libera sola al salir del alcance (ownership), sin <code>free</code> a mano y sin los errores de memoria de C++.</li>
          <li>Un juego así hace muchas cosas a la vez: generar chunks, red, física, dibujo. Rust revisa al compilar que esos hilos no se pisen los datos (concurrencia sin miedo).</li>
          <li>Los enums con <code>match</code> obligan a cubrir todos los casos: un bloque nuevo no se queda sin manejar.</li>
        </ul>`,
    },
  ],
};
