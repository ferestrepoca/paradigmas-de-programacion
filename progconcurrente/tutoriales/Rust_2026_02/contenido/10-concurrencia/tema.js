import { exactamente } from "../../js/verificar.js";

const LADO = 16;

// Pirámide de arena de base 16 × 16: la capa y va de y a LADO - 1 - y.
function piramide() {
  const lista = [];
  for (let y = 0; y < LADO / 2; y++)
    for (let x = y; x < LADO - y; x++)
      for (let z = y; z < LADO - y; z++) lista.push([x, y, z, "Arena"]);
  return lista;
}

// Colina: la altura baja con la distancia al centro (8, 8). Pasto arriba, tierra abajo.
function colina() {
  const lista = [];
  for (let x = 0; x < 16; x++)
    for (let z = 0; z < 16; z++) {
      const altura = Math.max(1, 8 - Math.trunc(((x - 8) ** 2 + (z - 8) ** 2) / 10));
      for (let y = 0; y < altura; y++) lista.push([x, y, z, y === altura - 1 ? "Pasto" : "Tierra"]);
    }
  return lista;
}

// Torre hueca de 6 × 6 y 8 de alto: cada uno de los 4 muros lo arma un hilo.
function torreHueca() {
  const lista = [];
  for (let y = 0; y < 8; y++)
    for (let x = 0; x < 6; x++)
      for (let z = 0; z < 6; z++)
        if (x === 0 || x === 5 || z === 0 || z === 5) lista.push([x, y, z, "Ladrillo"]);
  return lista;
}

// Revisa que los bloques los hayan puesto exactamente los hilos 1, 2, 3 y 4.
function cuatroHilos(mundo) {
  const hilos = new Set(mundo.lista().map((b) => b.hilo));
  for (const h of [1, 2, 3, 4]) {
    if (!hilos.has(h)) return `El hilo ${h} no puso ningún bloque. Cada uno de los 4 hilos debe construir su parte.`;
  }
  if (hilos.has(0)) return "El hilo principal (main) también puso bloques; deja todo el trabajo a los 4 hilos.";
  return null;
}

export default {
  titulo: "Concurrencia sin miedo",
  minutos: 7,
  nivel: "Avanzado",

  teoria: [
    {
      titulo: "Por qué Rust promete concurrencia sin miedo",
      texto: `
        <p>Una <b>carrera de datos</b> pasa cuando dos hilos tocan el mismo dato a la vez y al menos uno escribe. En C o Java compila y falla de vez en cuando.</p>
        <p>En Rust las mismas reglas de ownership la impiden: un dato tiene un dueño, y o hay muchos lectores o hay un solo escritor. Si el código podría tener una carrera, <b>no compila</b>.</p>
        <p>Los traits <code>Send</code> (se puede mover a otro hilo) y <code>Sync</code> (se puede compartir entre hilos) los pone el compilador solo.</p>`,
    },
    {
      titulo: "Hilos con spawn, move y join",
      texto: `
        <p><code>thread::spawn</code> crea un hilo que corre una closure. Con <code>move</code> la closure se queda con las variables que usa; sin <code>move</code> el compilador avisa que el hilo podría vivir más que ellas (E0373).</p>
        <p><code>join</code> espera a que el hilo termine.</p>`,
      codigo: String.raw`use std::thread;

fn main() {
    let mut hilos = Vec::new();
    for n in 0..4 {
        hilos.push(thread::spawn(move || {
            poner_bloque(n, 0, 0, Bloque::Oro);
            println!("soy el hilo {n}");
        }));
    }
    for h in hilos {
        h.join().unwrap();
    }
}`,
    },
    {
      titulo: "Compartir datos: Arc y Mutex",
      texto: `
        <p><code>Arc</code> es un contador de referencias que se puede compartir entre hilos: cada hilo tiene su copia del <code>Arc</code>, pero todas apuntan al mismo dato.</p>
        <p><code>Mutex</code> deja que un solo hilo a la vez cambie el dato. <code>lock()</code> lo toma y se suelta solo al salir del bloque.</p>
        <p>Otra opción es no compartir nada y mandar mensajes por un <b>canal</b> (<code>mpsc</code>).</p>`,
      codigo: String.raw`use std::sync::{Arc, Mutex};
use std::thread;

let total = Arc::new(Mutex::new(0));
let mut hilos = Vec::new();
for _ in 0..4 {
    let total = Arc::clone(&total);
    hilos.push(thread::spawn(move || {
        *total.lock().unwrap() += 1;
    }));
}
for h in hilos { h.join().unwrap(); }
println!("{}", total.lock().unwrap()); // 4`,
    },
  ],

  retos: [
    {
      id: "piramide",
      titulo: "Cuatro hilos, una pirámide",
      enVivo: true,
      archivo: "piramide",
      errorEsperado: "E0373",
      colorPorHilo: true,
      enunciado: `Cuatro hilos construyen cada uno un cuarto de una pirámide de arena de base 16 × 16. Un contador compartido cuenta los bloques. No compila: arréglalo. Después ejecuta varias veces y mira con los colores cómo el orden de los hilos cambia en cada ejecución.`,
      pistas: [
        "El error E0373 dice que la closure del hilo toma prestadas variables de <code>main</code> que podrían morir antes que el hilo.",
        "Una closure puede quedarse con las variables que usa si se escribe con <code>move</code>.",
        "Cambia <code>thread::spawn(|| {</code> por <code>thread::spawn(move || {</code>",
      ],
      camara: { objetivo: [8, 2, 8], posicion: [-8, 18, 26] },
      verificar(mundo, salida) {
        const forma = exactamente(mundo, piramide());
        if (forma) return forma;
        const hilos = cuatroHilos(mundo);
        if (hilos) return hilos;
        if (!salida.includes(`Bloques puestos: ${mundo.total}`))
          return `El programa debería imprimir "Bloques puestos: ${mundo.total}".`;
        return null;
      },
    },
    {
      id: "colina",
      titulo: "Un Vec compartido entre hilos",
      archivo: "colina",
      errorEsperado: "E0382",
      enunciado: `Cuatro hilos calculan la altura de las columnas de una colina y las guardan en el mismo <code>Vec</code>; después <code>main</code> la construye. No compila, porque el primer hilo se lleva el <code>Vec</code> y los demás ya no lo tienen. Compártelo con <code>Arc&lt;Mutex&lt;...&gt;&gt;</code>.`,
      pistas: [
        "Cada hilo necesita su propio acceso al mismo <code>Vec</code>. Eso es lo que da <code>Arc</code>, y <code>Mutex</code> deja que uno a la vez lo cambie.",
        "Crea <code>let columnas = Arc::new(Mutex::new(Vec::new()));</code> y antes de cada <code>spawn</code> haz <code>let columnas = Arc::clone(&amp;columnas);</code>",
        "Dentro del hilo: <code>columnas.lock().unwrap().push((x, z, altura));</code>. Al final: <code>for &amp;(x, z, altura) in columnas.lock().unwrap().iter() { ... }</code>",
      ],
      camara: { objetivo: [8, 3, 8], posicion: [-8, 16, 26] },
      verificar: (mundo) => exactamente(mundo, colina()),
    },
    {
      id: "canal",
      titulo: "Productores y un consumidor con un canal",
      archivo: "canal",
      colorPorHilo: true,
      enunciado: `Cuatro hilos mandan por un canal las posiciones de un muro cada uno, y <code>main</code> las recibe y pone los bloques de una torre hueca de ladrillo de 6 × 6 y 8 de alto. Ahora los hilos ponen los bloques ellos mismos. Cámbialo para que los hilos solo <b>manden</b> posiciones y <code>main</code> ponga todos los bloques. Si no sueltas el emisor original, <code>main</code> se queda esperando para siempre.`,
      pistas: [
        "<code>let (tx, rx) = mpsc::channel();</code> crea el canal. Cada hilo necesita su propio <code>tx.clone()</code> y manda con <code>tx.send((x, y, z)).unwrap()</code>.",
        "<code>for (x, y, z) in rx { ... }</code> recibe hasta que todos los emisores se cierran. El <code>tx</code> original también es un emisor.",
        "Después de crear los hilos escribe <code>drop(tx);</code> y luego el <code>for</code> que recibe y llama a <code>poner_bloque</code>.",
      ],
      camara: { objetivo: [3, 4, 3], posicion: [-8, 14, 16] },
      verificar(mundo) {
        const forma = exactamente(mundo, torreHueca());
        if (forma) return forma;
        const hilos = new Set(mundo.lista().map((b) => b.hilo));
        if (hilos.size !== 1 || !hilos.has(0)) return "Todos los bloques los debe poner main (hilo 0); los hilos solo mandan posiciones.";
        return null;
      },
    },
  ],
};
