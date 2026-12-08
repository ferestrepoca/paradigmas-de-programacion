export default {
  titulo: "Instalar y empezar",

  teoria: [
    {
      tipo: "tarjetas",
      titulo: "Instalar Rust",
      entrada: `La página oficial, <b>rust-lang.org/tools/install</b>, reconoce el sistema operativo del computador y muestra el instalador o el comando que corresponde. Estos son los que da para cada caso.`,
      columnas: 3,
      tarjetas: [
        {
          titulo: "Windows",
          sistema: "windows",
          texto: `<p>Se descarga y se abre <code>rustup-init.exe</code> (hay versión para x64 y para ARM64). Si falta, el instalador ofrece instalar las herramientas de C++ de Visual Studio, que Rust usa para enlazar los programas.</p>`,
        },
        {
          titulo: "macOS, Linux y WSL",
          sistema: "unix",
          texto: `<p>Un solo comando en la terminal baja rustup y deja instalada la versión estable:</p>`,
          comandos: ["curl --proto '=https' --tlsv1.2 -sSf https://sh.rustup.rs | sh"],
        },
        {
          titulo: "Con un gestor de paquetes",
          texto: `<p>Debian 13, Ubuntu 24.04 o más nuevo, y Homebrew en macOS, traen rustup en sus paquetes. Después se elige la versión estable:</p>`,
          comandos: ["sudo apt install rustup", "brew install rustup", "rustup default stable"],
        },
      ],
      pie: `Para revisar que quedó bien: <code>rustc --version</code> y <code>cargo --version</code>. Para actualizar más adelante: <code>rustup update</code>.`,
    },
    {
      tipo: "tarjetas",
      titulo: "rustup y Cargo",
      entrada: "Al instalar quedan dos programas que se usan todo el tiempo. Uno maneja las versiones de Rust y el otro maneja cada proyecto.",
      columnas: 2,
      tarjetas: [
        {
          titulo: "rustup instala y actualiza Rust",
          texto: `<p>Baja el compilador <code>rustc</code>, Cargo y la librería estándar, y los deja en <code>~/.cargo/bin</code>. Sale una versión estable nueva cada seis semanas y <code>rustup update</code> la trae.</p>
            <p>También permite tener varias versiones a la vez (stable, beta y nightly) y agregar otras plataformas, como WebAssembly.</p>`,
          comandos: ["rustup update", "rustup target add wasm32-unknown-unknown"],
        },
        {
          titulo: "Cargo maneja el proyecto",
          texto: `<p>Es el gestor de paquetes y de proyectos. Crea la carpeta, compila, ejecuta, corre las pruebas y baja las librerías (en Rust se llaman <i>crates</i>) desde crates.io. Lo que el proyecto necesita se anota en <code>Cargo.toml</code>.</p>`,
          comandos: ["cargo new mundo", "cargo run", "cargo check", "cargo add rand"],
        },
      ],
    },
    {
      tipo: "tarjetas",
      titulo: "El editor",
      columnas: 3,
      tarjetas: [
        {
          titulo: "rust-analyzer en VS Code",
          texto: `<p>Es la extensión oficial. Completa el código, muestra los tipos que deduce el compilador, marca los errores mientras se escribe y deja saltar a la definición de cualquier cosa.</p>`,
          comandos: ["code --install-extension rust-lang.rust-analyzer"],
        },
        {
          titulo: "Antigravity, Cursor y otros",
          texto: `<p>Están hechos sobre VS Code, así que usan la misma extensión. Antigravity busca las extensiones en Open VSX; si rust-analyzer no aparece, se baja el archivo <code>.vsix</code> de la página de versiones de rust-analyzer en GitHub y se instala desde el menú de extensiones.</p>`,
        },
        {
          titulo: "Asistentes de IA",
          texto: `<p>Codex, Claude Code o el agente de Antigravity se agregan como extensiones y escriben o explican código. Con Rust hay una red de seguridad: si lo que proponen tiene un error de memoria o de hilos, el compilador no lo deja pasar.</p>`,
        },
      ],
    },
    {
      titulo: "Cómo funciona este tutorial",
      texto: `
        <p>Cada tema tiene una o dos diapositivas de teoría y uno o más retos. En los retos se escribe Rust de verdad y el resultado aparece en un mundo de cubos.</p>
        <p>No hace falta instalar nada: el código se compila en el Rust Playground oficial (o en nuestro servidor) junto con unas funciones ya listas para trabajar con el mundo.</p>
        <p>Con las flechas se pasa de diapositiva, con <code>I</code> se abre el índice y con <code>Ctrl + Enter</code> se ejecuta el código.</p>`,
      codigo: String.raw`// Funciones que el mundo ya trae:
poner_bloque(x, y, z, Bloque::Piedra);   // pone un bloque
quitar_bloque(x, y, z);                 // deja aire
bloque_en(x, y, z)       // -> Option<Bloque>
mover_personaje(x, y, z);               // camina hasta allá

// Bloques: Pasto, Tierra, Piedra, Arena, Agua, Madera,
// Hojas, Vidrio, Ladrillo, Oro, Nieve, Lava`,
    },
  ],
};
