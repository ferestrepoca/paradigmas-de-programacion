// Una foto con cifras y, al lado, 100 cubos que cambian con cada botón: pasto
// es lo que coincide y lava lo que no. Un cubo es 1 %.
//   { titulo, foto: { imagen, alt, pie }, cifras: [[numero, texto]],
//     pregunta, leyenda: [bien, mal], pasos: [{ boton, porcentaje, texto }], fuente? }
import { crearElemento } from "./comun.js";

// Orden fijo, pero revuelto, en que los cubos se vuelven pasto (37 y 100 son primos entre sí).
const ORDEN = Array.from({ length: 100 }, (_, i) => (i * 37 + 11) % 100);

export function crearCubos(diapo) {
  const cifras = diapo.cifras.map(([n, texto]) => `<div class="cifra"><strong>${n}</strong><span>${texto}</span></div>`);
  const botones = diapo.pasos.map((p) => `<button class="paso">${p.boton}</button>`);

  const seccion = crearElemento(`
    <section class="diapo tarjetas">
      <div class="contenido">
        <h2>${diapo.titulo}</h2>
        <div class="dos-columnas">
          <div class="edificio">
            <figure><img src="${diapo.foto.imagen}" alt="${diapo.foto.alt}"><figcaption>${diapo.foto.pie}</figcaption></figure>
            <div class="cifras">${cifras.join("")}</div>
          </div>
          <div class="panel-cubos">
            <h3>${diapo.pregunta}</h3>
            <div class="pasos">${botones.join("")}</div>
            <div class="cubos">${"<span></span>".repeat(100)}</div>
            <p class="cubos-leyenda"><span class="pasto"></span>${diapo.leyenda[0]}<span class="lava"></span>${diapo.leyenda[1]}</p>
            <div class="cubos-resultado"><strong></strong><p></p></div>
          </div>
        </div>
        ${diapo.fuente ? `<p class="fuente">${diapo.fuente}</p>` : ""}
      </div>
    </section>`);

  const cubos = [...seccion.querySelectorAll(".cubos span")];
  const pasos = [...seccion.querySelectorAll(".paso")];

  function mostrar(indice) {
    const paso = diapo.pasos[indice];
    // Solo cuenta como pasto el 1 % completo: con 99,6 % queda un cubo de lava.
    const iguales = Math.floor(paso.porcentaje);
    ORDEN.forEach((cubo, i) => {
      cubos[cubo].className = i < iguales ? "pasto" : "lava";
      cubos[cubo].style.transitionDelay = `${cubo * 4}ms`;
    });
    pasos.forEach((b, i) => b.classList.toggle("principal", i === indice));
    seccion.querySelector(".cubos-resultado strong").textContent = `${String(paso.porcentaje).replace(".", ",")} %`;
    seccion.querySelector(".cubos-resultado p").innerHTML = paso.texto;
  }

  pasos.forEach((b, i) => (b.onclick = () => mostrar(i)));
  mostrar(0);
  return { elemento: seccion, activar: () => mostrar(0) };
}
