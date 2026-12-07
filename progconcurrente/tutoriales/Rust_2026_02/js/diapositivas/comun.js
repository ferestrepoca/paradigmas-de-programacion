// Piezas que comparten varios componentes de diapositiva.

// Crea un elemento a partir de un pedazo de HTML.
export function crearElemento(html) {
  const plantilla = document.createElement("template");
  plantilla.innerHTML = html.trim();
  return plantilla.content.firstElementChild;
}

// Bloque de código Rust con colores (usa el modo "rust" de CodeMirror).
export function codigoRust(texto) {
  const pre = document.createElement("pre");
  pre.className = "codigo cm-s-tutorial";
  CodeMirror.runMode(texto.trim(), "rust", pre);
  return pre;
}

// Comandos de terminal, uno por línea, cada uno con su botón de copiar.
export function terminal(comandos) {
  const caja = crearElemento(`<div class="terminal"></div>`);
  for (const comando of comandos) {
    const linea = crearElemento(`<div class="terminal-linea"><code></code><button class="copiar">Copiar</button></div>`);
    linea.querySelector("code").textContent = comando;
    const boton = linea.querySelector("button");
    boton.onclick = async () => {
      await navigator.clipboard.writeText(comando);
      boton.textContent = "Copiado";
      setTimeout(() => (boton.textContent = "Copiar"), 1500);
    };
    caja.appendChild(linea);
  }
  return caja;
}
