// La regla de los préstamos con una olla de sopa: leer es sacar sopa con un
// cucharón y cambiar es echarle cilantro. Tres botones muestran los tres casos.
//   { titulo, texto, codigo, casos: [{ boton, escena, bien, veredicto }] }
// "escena" es "miran", "cambia" o "ambos".
import { crearElemento, codigoRust } from "./comun.js";

const IZQUIERDA = 95;
const CENTRO = 300;
const DERECHA = 505;

// Un cocinero. "mira" corre los ojos: 1 hacia la derecha, -1 hacia la izquierda.
const cocinero = (x, color, mira, y = 0) => `
  <g transform="translate(${x} ${y})">
    <path d="M-40 300 V205 Q-40 165 0 165 Q40 165 40 205 V300 Z" fill="${color}"/>
    <circle cy="132" r="29" fill="#e9bd92"/>
    <path d="M-27 112 Q-42 78 -14 78 Q0 60 14 78 Q42 78 27 112 Z" fill="#f4f2ee"/>
    <rect x="-27" y="104" width="54" height="12" rx="3" fill="#dcd8d0"/>
    <g fill="#fff"><circle cx="-10" cy="130" r="7"/><circle cx="10" cy="130" r="7"/></g>
    <g fill="#22252b"><circle cx="${-10 + mira * 3}" cy="132" r="3.6"/><circle cx="${10 + mira * 3}" cy="132" r="3.6"/></g>
    <path d="M-8 147 Q0 152 8 147" stroke="#8d5b3b" stroke-width="2.5" fill="none" stroke-linecap="round"/>
  </g>`;

const prestamo = (x, texto, color) => `
  <rect x="${x - 62}" y="308" width="124" height="28" rx="6" fill="#0c0e12" stroke="${color}"/>
  <text x="${x}" y="328" text-anchor="middle" class="sopa-codigo" fill="${color}">${texto}</text>`;

const OLLA = `
  <path d="M208 215 H188 V243 H208 M392 215 H412 V243 H392" fill="none" stroke="#596274" stroke-width="10" stroke-linejoin="round"/>
  <path d="M205 190 V270 Q205 300 235 300 H365 Q395 300 395 270 V190 Z" fill="#6d778a"/>
  <ellipse cx="300" cy="190" rx="95" ry="26" fill="#8a94a6"/>
  <ellipse cx="300" cy="191" rx="85" ry="20" fill="#e3a13f"/>`;

// Una hoja de cilantro centrada en el origen.
const HOJA = `<path d="M0 10 V2" stroke="#2c7a2f" stroke-width="2.5"/>
  <g fill="#45ad45"><circle cx="-6" cy="0" r="5.5"/><circle cx="6" cy="0" r="5.5"/><circle cy="-6" r="6"/></g>`;

// Hojas que caen desde la mano hasta distintos puntos de la sopa.
function cilantro(espera) {
  const hojas = [];
  for (let i = 0; i < 26; i++) {
    const angulo = i * 2.4; // reparte las hojas en espiral
    const radio = Math.sqrt((i + 0.5) / 26);
    const x = 300 + Math.cos(angulo) * radio * 70;
    const y = 189 + Math.sin(angulo) * radio * 12;
    hojas.push(`<g class="hoja" style="--x:${x.toFixed(0)}px; --y:${y.toFixed(0)}px; animation-delay:${espera + i * 85}ms">${HOJA}</g>`);
  }
  return hojas.join("");
}

const brazo = (espera) => `
  <path d="M475 195 Q430 160 372 112" stroke="#3f8f63" stroke-width="20" fill="none" stroke-linecap="round"/>
  <circle cx="368" cy="109" r="13" fill="#e9bd92"/>
  <g class="manojo" style="animation-delay:${espera}ms"><g transform="translate(352 118) scale(1.3)">${HOJA}</g><g transform="translate(340 106) scale(1.3)">${HOJA}</g><g transform="translate(358 98) scale(1.3)">${HOJA}</g></g>`;

// El brazo del lector con su cucharón, que sale de la olla lleno de sopa sin
// cilantro. Gira sobre el hombro.
const cucharon = (color) => `
  <g class="cucharon">
    <path d="M112 212 Q138 205 152 172" stroke="${color}" stroke-width="20" fill="none" stroke-linecap="round"/>
    <path d="M150 182 L160 92" stroke="#aab3c2" stroke-width="7" stroke-linecap="round"/>
    <circle cx="153" cy="166" r="13" fill="#e9bd92"/>
    <path d="M158 92 A37 37 0 0 0 232 92 Z" fill="#aab3c2"/>
    <ellipse cx="195" cy="92" rx="37" ry="11" fill="#c9d0db"/>
    <ellipse cx="195" cy="92" rx="31" ry="8" fill="#e3a13f"/>
  </g>`;
const alReves = (dibujo) => `<g transform="translate(600 0) scale(-1 1)">${dibujo}</g>`;

// Al final se comparan el cucharón y la olla.
const DIFERENCIA = `
  <g class="tarde">
    <text x="195" y="66" text-anchor="middle" class="sopa-rotulo">sin cilantro</text>
    <text x="300" y="262" text-anchor="middle" class="sopa-rotulo">con cilantro</text>
    <text x="262" y="158" text-anchor="middle" class="sopa-distinto">≠</text>
  </g>`;

const AZUL = "#5b8def";
const VERDE = "#5cc98a";
const ESPERA = 1700; // en "ambos", el cilantro cae cuando el lector ya sacó su sopa

const ESCENAS = {
  miran: `${cocinero(CENTRO, "#b0739d", 0, -48)}${cocinero(IZQUIERDA, "#4a6fb5", 1)}${cocinero(DERECHA, "#b8793f", -1)}${OLLA}
    ${cucharon("#4a6fb5")}${alReves(cucharon("#b8793f"))}
    ${prestamo(IZQUIERDA, "&amp;sopa", AZUL)}${prestamo(CENTRO, "&amp;sopa", AZUL)}${prestamo(DERECHA, "&amp;sopa", AZUL)}`,
  cambia: `${cocinero(DERECHA, "#3f8f63", -1)}${OLLA}${cilantro(400)}${brazo(0)}${prestamo(DERECHA, "&amp;mut sopa", VERDE)}`,
  ambos: `${cocinero(IZQUIERDA, "#4a6fb5", 1)}${cocinero(DERECHA, "#3f8f63", -1)}${OLLA}${cucharon("#4a6fb5")}${cilantro(ESPERA)}${brazo(ESPERA - 300)}${DIFERENCIA}
    ${prestamo(IZQUIERDA, "&amp;sopa", AZUL)}${prestamo(DERECHA, "&amp;mut sopa", VERDE)}`,
};

export function crearSopa(diapo) {
  const botones = diapo.casos.map((c) => `<button class="paso">${c.boton}</button>`);
  const seccion = crearElemento(`
    <section class="diapo teoria sopa">
      <div class="contenido">
        <h2>${diapo.titulo}</h2>
        <div class="teoria-cuerpo">
          <div class="texto">${diapo.texto}</div>
          <div class="sopa-panel">
            <div class="pasos">${botones.join("")}</div>
            <div class="sopa-escena"></div>
            <p class="sopa-veredicto"></p>
          </div>
        </div>
      </div>
    </section>`);
  seccion.querySelector(".texto").appendChild(codigoRust(diapo.codigo));

  const pasos = [...seccion.querySelectorAll(".paso")];
  function mostrar(indice) {
    const caso = diapo.casos[indice];
    pasos.forEach((b, i) => b.classList.toggle("principal", i === indice));
    // Volver a crear el dibujo reinicia la animación.
    seccion.querySelector(".sopa-escena").innerHTML =
      `<svg viewBox="0 8 600 332" role="img" aria-label="${caso.boton}">${ESCENAS[caso.escena]}</svg>`;
    const veredicto = crearElemento(`<p class="sopa-veredicto ${caso.bien ? "bien" : "mal"}">${caso.veredicto}</p>`);
    seccion.querySelector(".sopa-veredicto").replaceWith(veredicto);
  }
  pasos.forEach((b, i) => (b.onclick = () => mostrar(i)));
  mostrar(0);
  return { elemento: seccion, activar: () => mostrar(0) };
}
