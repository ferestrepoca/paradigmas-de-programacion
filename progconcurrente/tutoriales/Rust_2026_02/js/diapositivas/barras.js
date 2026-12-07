// Gráfica de barras a la izquierda y tarjetas a la derecha. Las barras crecen
// cada vez que la diapositiva se muestra.
//   { titulo, entrada?, barras: [{ nombre, valor, icono?, claro?, destacada?, texto?, grupo? }],
//     subtitulo, tarjetas: [{ titulo, texto }], fuente? }
// "claro" invierte un ícono negro para que se vea sobre el fondo oscuro.
// "texto" reemplaza el "+N %" que se muestra al lado de la barra.
// "grupo" separa medidas distintas: cada grupo lleva su rótulo y su propia escala.
import { crearElemento } from "./comun.js";

export function crearBarras(diapo) {
  const mayor = {};
  for (const b of diapo.barras) mayor[b.grupo] = Math.max(mayor[b.grupo] ?? 0, b.valor);
  const barras = diapo.barras.map((b, i) => `
    ${b.grupo && b.grupo !== diapo.barras[i - 1]?.grupo ? `<p class="barras-grupo">${b.grupo}</p>` : ""}
    <div class="barra${b.destacada ? " destacada" : ""}">
      <span class="barra-nombre">${b.icono ? `<img class="${b.claro ? "claro" : ""}" src="${b.icono}" alt="">` : ""}${b.nombre}</span>
      <div class="barra-pista"><span class="barra-relleno" data-ancho="${(b.valor / mayor[b.grupo]) * 100}%"></span></div>
      <span class="barra-valor">${b.texto ?? `+${b.valor} %`}</span>
    </div>`);
  const tarjetas = diapo.tarjetas.map((t) => `
    <article class="tarjeta"><h3>${t.titulo}</h3><div class="tarjeta-texto">${t.texto}</div></article>`);

  const seccion = crearElemento(`
    <section class="diapo tarjetas">
      <div class="contenido">
        <h2>${diapo.titulo}</h2>
        ${diapo.entrada ? `<p class="entrada">${diapo.entrada}</p>` : ""}
        <div class="dos-columnas">
          <div class="barras"><p class="barras-titulo">${diapo.subtitulo}</p>${barras.join("")}</div>
          <div class="pila">${tarjetas.join("")}</div>
        </div>
        ${diapo.fuente ? `<p class="fuente">${diapo.fuente}</p>` : ""}
      </div>
    </section>`);

  const rellenos = [...seccion.querySelectorAll(".barra-relleno")];
  function activar() {
    rellenos.forEach((r) => (r.style.width = "0"));
    seccion.offsetWidth; // obliga a dibujar las barras en cero antes de crecer
    rellenos.forEach((r) => (r.style.width = r.dataset.ancho));
  }
  return { elemento: seccion, activar };
}
