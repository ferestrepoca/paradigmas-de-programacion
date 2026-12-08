// Registro de componentes: cada diapositiva de contenido/ dice su "tipo" y aquí
// se elige la función que la arma. Sin "tipo" es teoría. Los retos van aparte.
import { crearTeoria } from "./teoria.js";
import { crearPortada } from "./portada.js";
import { crearLineaTiempo } from "./lineaTiempo.js";
import { crearTarjetas } from "./tarjetas.js";
import { crearFotos } from "./fotos.js";
import { crearBarras } from "./barras.js";
import { crearCubos } from "./cubos.js";
import { crearSopa } from "./sopa.js";
import { crearGaleria } from "./galeria.js";

export { crearReto } from "./reto.js";

const COMPONENTES = {
  teoria: crearTeoria,
  portada: crearPortada,
  "linea-tiempo": crearLineaTiempo,
  tarjetas: crearTarjetas,
  fotos: crearFotos,
  barras: crearBarras,
  cubos: crearCubos,
  sopa: crearSopa,
  galeria: crearGaleria,
};

export function crearDiapositiva(diapo) {
  const crear = COMPONENTES[diapo.tipo ?? "teoria"];
  if (!crear) throw new Error(`No hay componente para el tipo "${diapo.tipo}"`);
  return crear(diapo);
}
