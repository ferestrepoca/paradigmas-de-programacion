// Modelo del mundo: qué bloque hay en cada posición y qué hilo lo puso.
// No toca la página, así que también se usa en las pruebas con Node.

export const TIPOS_DE_BLOQUE = [
  "Pasto", "Tierra", "Piedra", "Arena", "Agua", "Madera",
  "Hojas", "Vidrio", "Ladrillo", "Oro", "Nieve", "Lava",
  "Cuarzo", "Teja", "Amarillo", "Azul", "Rojo", "Liana", "Flor", "Poste", "Farol", "Vela",
];

const clave = (x, y, z) => `${x},${y},${z}`;

export class Mundo {
  constructor(inicial = []) {
    this.bloques = new Map(); // "x,y,z" -> { x, y, z, tipo, hilo }
    this.personaje = null;
    for (const [x, y, z, tipo] of inicial) {
      this.bloques.set(clave(x, y, z), { x, y, z, tipo, hilo: 0 });
    }
  }

  aplicar(accion) {
    const { x, y, z } = accion;
    if (accion.tipo === "poner") {
      this.bloques.set(clave(x, y, z), { x, y, z, tipo: accion.bloque, hilo: accion.hilo });
    } else if (accion.tipo === "quitar") {
      this.bloques.delete(clave(x, y, z));
    } else if (accion.tipo === "personaje") {
      this.personaje = { x, y, z };
    }
  }

  en(x, y, z) {
    return this.bloques.get(clave(x, y, z))?.tipo ?? null;
  }

  lista() {
    return [...this.bloques.values()];
  }

  contar(tipo) {
    return this.lista().filter((b) => b.tipo === tipo).length;
  }

  get total() {
    return this.bloques.size;
  }
}

// Separa la salida del programa: las líneas "@@" son acciones sobre el mundo,
// el resto es lo que el estudiante imprimió con println!.
export function leerSalida(stdout) {
  const acciones = [];
  const texto = [];
  let limite = null;
  for (const linea of stdout.split("\n")) {
    if (!linea.startsWith("@@ ")) {
      texto.push(linea);
      continue;
    }
    const partes = linea.slice(3).trim().split(" ");
    const [tipo, x, y, z] = partes;
    if (tipo === "poner") {
      acciones.push({ tipo, x: +x, y: +y, z: +z, bloque: partes[4], hilo: +partes[5] });
    } else if (tipo === "quitar") {
      acciones.push({ tipo, x: +x, y: +y, z: +z, hilo: +partes[4] });
    } else if (tipo === "personaje") {
      acciones.push({ tipo, x: +x, y: +y, z: +z });
    } else if (tipo === "limite") {
      limite = +x;
    }
  }
  return { acciones, texto: texto.join("\n").trimEnd(), limite };
}
