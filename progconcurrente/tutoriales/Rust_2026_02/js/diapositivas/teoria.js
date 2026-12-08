// Diapositiva de teoría: título, texto corto y, si hay, un ejemplo de código.
//   { titulo, texto, codigo? }
import { crearElemento, codigoRust } from "./comun.js";

export function crearTeoria(diapo) {
  const seccion = crearElemento(`
    <section class="diapo teoria">
      <div class="contenido">
        <h2>${diapo.titulo}</h2>
        <div class="teoria-cuerpo">
          <div class="texto">${diapo.texto ?? ""}</div>
        </div>
      </div>
    </section>`);
  if (diapo.codigo) seccion.querySelector(".teoria-cuerpo").appendChild(codigoRust(diapo.codigo));
  return { elemento: seccion };
}
