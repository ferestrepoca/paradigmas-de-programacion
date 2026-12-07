// Diapositiva de fotos: una fila de momentos, cada uno con su imagen y su año.
//   { titulo, fotos: [{ imagen, alt, anio, titulo, texto, logo? }], creditos? }
// "logo" muestra la imagen completa sobre fondo claro, sin recortarla.
import { crearElemento } from "./comun.js";

export function crearFotos(diapo) {
  const fotos = diapo.fotos.map((f) => `
    <figure class="foto">
      <div class="foto-marco${f.logo ? " logo" : ""}"><img src="${f.imagen}" alt="${f.alt}"></div>
      <figcaption>
        <span class="foto-anio">${f.anio}</span>
        <h3>${f.titulo}</h3>
        <p>${f.texto}</p>
      </figcaption>
    </figure>`);

  const seccion = crearElemento(`
    <section class="diapo tarjetas fotos">
      <div class="contenido">
        <h2>${diapo.titulo}</h2>
        <div class="fotos-fila" style="--columnas: ${diapo.fotos.length}">${fotos.join("")}</div>
        ${diapo.creditos ? `<p class="fuente">${diapo.creditos}</p>` : ""}
      </div>
    </section>`);
  return { elemento: seccion };
}
