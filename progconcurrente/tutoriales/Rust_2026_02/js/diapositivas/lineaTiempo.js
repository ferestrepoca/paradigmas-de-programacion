// Línea de tiempo con un carril por lenguaje y la lista de hitos debajo.
//   { titulo, desde, hasta, lenguajes: [{ nombre, color, icono?, claro?, hitos: [[año, texto]] }] }
// El carril empieza en el primer hito y llega hasta "hasta".
import { crearElemento } from "./comun.js";

export function crearLineaTiempo(diapo) {
  const { desde, hasta } = diapo;
  const posicion = (anio) => `${((anio - desde) / (hasta - desde)) * 100}%`;

  const carriles = diapo.lenguajes.map(({ nombre, color, hitos }) => {
    const puntos = hitos
      .map(([anio, texto]) => `<span class="punto" style="left: ${posicion(anio)}" title="${anio}: ${texto.replaceAll('"', "&quot;")}"></span>`)
      .join("");
    return `
      <div class="carril" style="--color: ${color}">
        <span class="carril-nombre">${nombre}</span>
        <div class="carril-pista">
          <span class="carril-barra" style="left: ${posicion(hitos[0][0])}"></span>
          ${puntos}
        </div>
      </div>`;
  });

  const decadas = [];
  for (let anio = Math.ceil(desde / 10) * 10; anio <= hasta; anio += 10) {
    decadas.push(`<span style="left: ${posicion(anio)}">${anio}</span>`);
  }

  const columnas = diapo.lenguajes.map(({ nombre, color, icono, claro, hitos }) => `
    <div class="hitos" style="--color: ${color}">
      <h3>${icono ? `<img class="${claro ? "claro" : ""}" src="${icono}" alt="">` : ""}${nombre}</h3>
      <dl>${hitos.map(([anio, texto]) => `<dt>${anio}</dt><dd>${texto}</dd>`).join("")}</dl>
    </div>`);

  const seccion = crearElemento(`
    <section class="diapo linea-tiempo">
      <div class="contenido">
        <h2>${diapo.titulo}</h2>
        <div class="carriles">
          ${carriles.join("")}
          <div class="eje"><span class="carril-nombre"></span><div class="eje-marcas">${decadas.join("")}</div></div>
        </div>
        <div class="columnas-hitos">${columnas.join("")}</div>
      </div>
    </section>`);
  return { elemento: seccion };
}
