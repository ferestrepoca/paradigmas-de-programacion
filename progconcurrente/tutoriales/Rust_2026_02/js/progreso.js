// Lo que se guarda en el navegador: retos resueltos, código de cada reto y opciones.
const PREFIJO = "tutorial-rust:";

function leer(nombre, porDefecto) {
  const valor = localStorage.getItem(PREFIJO + nombre);
  return valor === null ? porDefecto : JSON.parse(valor);
}

function guardar(nombre, valor) {
  localStorage.setItem(PREFIJO + nombre, JSON.stringify(valor));
}

export const estaResuelto = (id) => leer("resueltos", []).includes(id);

export function marcarResuelto(id) {
  const resueltos = leer("resueltos", []);
  if (!resueltos.includes(id)) guardar("resueltos", [...resueltos, id]);
}

export const codigoGuardado = (id) => leer(`codigo:${id}`, null);
export const guardarCodigo = (id, codigo) => guardar(`codigo:${id}`, codigo);
export const borrarCodigo = (id) => localStorage.removeItem(`${PREFIJO}codigo:${id}`);

export const opcion = (nombre, porDefecto) => leer(`opcion:${nombre}`, porDefecto);
export const guardarOpcion = (nombre, valor) => guardar(`opcion:${nombre}`, valor);
