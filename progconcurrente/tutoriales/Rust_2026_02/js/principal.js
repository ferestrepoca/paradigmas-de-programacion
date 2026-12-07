// Arma las diapositivas a partir de contenido/ y maneja la navegación.
import { cargarTemas, cargarPreludio } from "./contenido.js";
import { BACKEND_EN_USO } from "./ejecutar.js";
import { Escena } from "./escena.js";
import { crearDiapositiva, crearReto } from "./diapositivas/index.js";
import * as progreso from "./progreso.js";

const temas = await cargarTemas();
const preludio = await cargarPreludio();
const escena = new Escena();
const contenedor = document.querySelector("#diapositivas");
const diapos = []; // { elemento, activar?, tema, titulo, reto? }
let actual = 0;
let numeroDeReto = 0;

const backend = () => BACKEND_EN_USO;

for (const tema of temas) {
  // Los temas con retos llevan número, sacado de la carpeta: "04-enums" es el tema 4.
  const numero = tema.retos ? parseInt(tema.carpeta, 10) : null;
  const datosTema = { numero, titulo: tema.titulo };
  for (const diapo of tema.teoria ?? []) {
    diapos.push({ ...crearDiapositiva(diapo), tema: datosTema, titulo: diapo.titulo });
  }
  (tema.retos ?? []).forEach((reto, i) => {
    const lado = numeroDeReto++ % 2 === 0 ? "izquierda" : "derecha"; // el editor alterna de lado
    const creado = crearReto(reto, { numero: `${numero}.${i + 1}`, lado, escena, preludio, backend, irAlSiguiente: () => ir(actual + 1) });
    diapos.push({ ...creado, tema: datosTema, titulo: reto.titulo, reto, numeroReto: `${numero}.${i + 1}` });
  });
}
diapos.forEach((d) => contenedor.appendChild(d.elemento));

function ir(indice) {
  actual = Math.max(0, Math.min(diapos.length - 1, indice));
  diapos.forEach((d, i) => d.elemento.classList.toggle("activa", i === actual));
  diapos[actual].activar?.();
  const { tema } = diapos[actual];
  document.querySelector("#tema-numero").textContent = tema.numero === null ? "" : `Tema ${tema.numero}`;
  document.querySelector("#tema-titulo").textContent = tema.titulo;
  document.querySelector("#contador").textContent = `${actual + 1} de ${diapos.length}`;
  document.querySelector("#avance span").style.width = `${((actual + 1) / diapos.length) * 100}%`;
  document.querySelector("#anterior").disabled = actual === 0;
  document.querySelector("#siguiente").disabled = actual === diapos.length - 1;
  history.replaceState(null, "", `#${actual + 1}`);
}

// --- Índice de temas ---

function armarIndice() {
  const lista = document.querySelector("#indice-lista");
  lista.innerHTML = "";
  let temaAnterior = null;
  let grupo = null;
  diapos.forEach((d, i) => {
    if (d.tema !== temaAnterior) {
      grupo = document.createElement("section");
      const h = document.createElement("h3");
      h.innerHTML = d.tema.numero === null ? d.tema.titulo : `<span>${d.tema.numero}</span>${d.tema.titulo}`;
      grupo.appendChild(h);
      lista.appendChild(grupo);
      temaAnterior = d.tema;
    }
    const boton = document.createElement("button");
    boton.className = d.reto ? "es-reto" : "";
    boton.classList.toggle("actual", i === actual);
    boton.innerHTML = d.reto ? `<span class="numero">Reto ${d.numeroReto}</span>${d.titulo}` : d.titulo;
    const enVivo = d.reto?.enVivo ? `<span class="etiqueta">En vivo</span>` : "";
    const resuelto = d.reto && progreso.estaResuelto(d.reto.id) ? `<span class="estado">Resuelto</span>` : "";
    if (enVivo || resuelto) boton.insertAdjacentHTML("beforeend", `<span class="marcas">${enVivo}${resuelto}</span>`);
    boton.onclick = () => {
      cerrarIndice();
      ir(i);
    };
    grupo.appendChild(boton);
  });
}

function abrirIndice() {
  armarIndice();
  document.querySelector("#indice").showModal();
}
const cerrarIndice = () => document.querySelector("#indice").close();

// --- Teclado: flechas para pasar, I para el índice ---

function escribiendo() {
  const activo = document.activeElement;
  return activo.closest(".CodeMirror") || ["INPUT", "SELECT", "TEXTAREA"].includes(activo.tagName);
}

document.addEventListener("keydown", (e) => {
  if (escribiendo() || e.ctrlKey || e.altKey || e.metaKey) {
    if (e.key === "Escape") document.activeElement.blur(); // Esc saca el foco del editor
    return;
  }
  const teclas = {
    ArrowRight: () => ir(actual + 1),
    PageDown: () => ir(actual + 1),
    ArrowLeft: () => ir(actual - 1),
    PageUp: () => ir(actual - 1),
    Home: () => ir(0),
    End: () => ir(diapos.length - 1),
    i: abrirIndice,
  };
  const accion = teclas[e.key];
  if (accion) {
    e.preventDefault();
    accion();
  }
});

// --- Barra superior ---

document.querySelector("#anterior").onclick = () => ir(actual - 1);
document.querySelector("#siguiente").onclick = () => ir(actual + 1);
document.querySelector("#abrir-indice").onclick = abrirIndice;
document.querySelector("#cerrar-indice").onclick = cerrarIndice;

function contarResueltos() {
  const retos = diapos.filter((d) => d.reto);
  const hechos = retos.filter((d) => progreso.estaResuelto(d.reto.id)).length;
  document.querySelector("#resueltos").textContent = `${hechos} de ${retos.length} retos resueltos`;
}
document.addEventListener("progreso", contarResueltos);
contarResueltos();

ir(parseInt(location.hash.slice(1), 10) - 1 || 0);
