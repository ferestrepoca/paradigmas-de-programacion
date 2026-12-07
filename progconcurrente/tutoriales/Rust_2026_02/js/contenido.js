// Carga los temas de contenido/ con el código inicial y la solución de cada reto.
import { TEMAS } from "../contenido/indice.js";

const leerConFetch = async (url) => (await fetch(url)).text();

export async function cargarTemas(leerTexto = leerConFetch) {
  const temas = [];
  for (const carpeta of TEMAS) {
    const base = new URL(`../contenido/${carpeta}/`, import.meta.url);
    const tema = (await import(new URL("tema.js", base))).default;
    for (const reto of tema.retos ?? []) {
      reto.inicial = await leerTexto(new URL(`${reto.archivo}.inicial.rs`, base));
      // Código Rust ya listo que se pega junto con el preludio.
      if (reto.conApoyo) reto.apoyo = await leerTexto(new URL(`${reto.archivo}.apoyo.rs`, base));
      if (!reto.sinSolucion) reto.solucion = await leerTexto(new URL(`${reto.archivo}.solucion.rs`, base));
    }
    temas.push({ carpeta, ...tema });
  }
  return temas;
}

export async function cargarPreludio(leerTexto = leerConFetch) {
  return leerTexto(new URL("../rust/preludio.rs", import.meta.url));
}
