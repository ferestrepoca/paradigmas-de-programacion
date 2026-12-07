export default {
  titulo: "Cierre",

  teoria: [
    {
      tipo: "tarjetas",
      titulo: "Lo que quedó por fuera",
      entrada: "Para que cupiera en la clase dejamos estos temas sin ver. Son el siguiente paso.",
      columnas: 3,
      tarjetas: [
        {
          titulo: "Macros propias",
          texto: `<p>Con <code>macro_rules!</code> uno escribe sus propias macros, como <code>println!</code> o <code>vec!</code>: código que genera código al compilar.</p>`,
        },
        {
          titulo: "unsafe",
          texto: `<p>La salida de emergencia para hacer lo que el compilador no puede revisar, como usar punteros crudos o llamar código de C.</p>`,
        },
        {
          titulo: "async / await",
          texto: `<p>Miles de tareas que esperan red o disco sin un hilo para cada una. Lo usual es hacerlo con la librería <b>Tokio</b>.</p>`,
        },
        {
          titulo: "Lifetimes a mano",
          texto: `<p>Casi siempre el compilador los deduce. A veces hay que escribirlos, como en <code>fn mayor&lt;'a&gt;(x: &amp;'a str, y: &amp;'a str) -&gt; &amp;'a str</code>.</p>`,
        },
        {
          titulo: "Rc, RefCell y Weak",
          texto: `<p>Para cuando un dato tiene varios dueños, como un árbol donde los hijos apuntan al padre.</p>`,
        },
        {
          titulo: "Rayon",
          texto: `<p>Paraleliza datos sin escribir hilos a mano. Cambiar <code>.iter()</code> por <code>.par_iter()</code> reparte el trabajo entre los núcleos.</p>`,
        },
      ],
    },
    {
      tipo: "tarjetas",
      titulo: "Para seguir aprendiendo",
      columnas: 3,
      tarjetas: [
        {
          titulo: "The Rust Programming Language",
          texto: `<p>El libro oficial, gratis en línea.</p><p><code>doc.rust-lang.org/book</code></p>`,
        },
        {
          titulo: "Rust by Example",
          texto: `<p>Ejemplos cortos que se pueden correr en la página.</p><p><code>doc.rust-lang.org/rust-by-example</code></p>`,
        },
        {
          titulo: "Rust Playground",
          texto: `<p>Para probar código sin instalar nada. Es donde compilan los retos de este tutorial.</p><p><code>play.rust-lang.org</code></p>`,
        },
        {
          titulo: "Rustlings",
          ancho: 2,
          texto: `<p>Ejercicios cortos que se resuelven arreglando errores del compilador, igual que los retos de hoy. Después de <code>init</code> se entra a la carpeta y se corre <code>rustlings</code>.</p>`,
          comandos: ["cargo install rustlings", "rustlings init"],
        },
        {
          titulo: "evcxr_jupyter",
          texto: `<p>Un kernel de Jupyter para correr Rust en notebooks.</p>`,
          comandos: ["cargo install --locked evcxr_jupyter", "evcxr_jupyter --install"],
        },
      ],
      pie: `Este tutorial queda publicado con todos los retos para practicar: <b>thankstochatgpt.github.io/tutorial-rust-cubos</b>`,
    },
    {
      tipo: "portada",
      titulo: "Gracias",
      subtitulo: "¿Preguntas?",
      integrantes: ["Kevin, Victor, Keynes, Daniel y Jonathan"],
    },
  ],
};
