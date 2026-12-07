// Portada y cierre: título grande, una línea debajo y datos del curso.
//   { titulo, logo?, subtitulo?, detalles?: [texto], integrantes?: [nombre] }
import { crearElemento } from "./comun.js";

// Bloques que adornan la portada, con las mismas texturas del mundo.
const BLOQUES = ["pasto_lado", "tierra", "piedra", "madera_lado", "ladrillo", "oro", "agua", "lava"];

export function crearPortada(diapo) {
  const bloques = BLOQUES.map((b) => `<img src="texturas/${b}.png" alt="">`).join("");
  const integrantes = diapo.integrantes?.length
    ? `<p class="integrantes">${diapo.integrantes.join("<br>")}</p>`
    : "";
  const seccion = crearElemento(`
    <section class="diapo portada">
      <div class="contenido">
        ${diapo.logo ? `<img class="portada-logo claro" src="${diapo.logo}" alt="Logo de Rust">` : ""}
        <div class="bloques">${bloques}</div>
        <h1>${diapo.titulo}</h1>
        ${diapo.subtitulo ? `<p class="subtitulo">${diapo.subtitulo}</p>` : ""}
        ${(diapo.detalles ?? []).map((d) => `<p class="detalle">${d}</p>`).join("")}
        ${integrantes}
      </div>
    </section>`);
  return { elemento: seccion };
}
