// Diapositiva de tarjetas: un título, una entrada opcional y una cuadrícula.
//   { titulo, entrada?, columnas?, pie?,
//     tarjetas: [{ titulo, texto, comandos?: [texto], destacada?, ancho?, sistema?, icono? }] }
// "destacada" ocupa todo el ancho. "ancho" dice cuántas columnas ocupa la tarjeta. "sistema" ("windows" o "unix") marca la
// tarjeta que corresponde al sistema operativo de quien está viendo la página.
import { crearElemento, terminal } from "./comun.js";

const sistemaActual = /Windows/i.test(navigator.userAgent) ? "windows" : "unix";

export function crearTarjetas(diapo) {
  const seccion = crearElemento(`
    <section class="diapo tarjetas">
      <div class="contenido">
        <h2>${diapo.titulo}</h2>
        ${diapo.entrada ? `<p class="entrada">${diapo.entrada}</p>` : ""}
        <div class="cuadricula" style="--columnas: ${diapo.columnas ?? 3}"></div>
        ${diapo.pie ? `<p class="pie">${diapo.pie}</p>` : ""}
      </div>
    </section>`);

  const cuadricula = seccion.querySelector(".cuadricula");
  cuadricula.classList.toggle("amplia", diapo.tarjetas.length <= 4);
  for (const t of diapo.tarjetas) {
    const suya = t.sistema === sistemaActual;
    const tarjeta = crearElemento(`
      <article class="tarjeta${t.destacada ? " destacada" : ""}${suya ? " suya" : ""}"${t.ancho ? ` style="grid-column: span ${t.ancho}"` : ""}>
        <h3>${t.icono ? `<img src="${t.icono}" alt="">` : ""}${t.titulo}${suya ? `<span class="marca">Tu sistema</span>` : ""}</h3>
        <div class="tarjeta-texto">${t.texto ?? ""}</div>
      </article>`);
    if (t.comandos) tarjeta.appendChild(terminal(t.comandos));
    cuadricula.appendChild(tarjeta);
  }
  return { elemento: seccion };
}
