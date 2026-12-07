// Un título y una fila de imágenes grandes, sin más texto.
//   { titulo, imagenes: [ruta] }
import { crearElemento } from "./comun.js";

export function crearGaleria(diapo) {
  const imagenes = diapo.imagenes.map((ruta) => `<img src="${ruta}" alt="">`);
  return {
    elemento: crearElemento(`
      <section class="diapo tarjetas galeria">
        <div class="contenido">
          <h2>${diapo.titulo}</h2>
          <div class="galeria-fila">${imagenes.join("")}</div>
        </div>
      </section>`),
  };
}
