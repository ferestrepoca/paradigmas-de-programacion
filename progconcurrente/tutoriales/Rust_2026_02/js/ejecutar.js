// Manda el código a compilar y correr. Los dos backends tienen la misma API:
// la del Rust Playground oficial.

export const BACKENDS = {
  playground: { nombre: "Rust Playground oficial", url: "https://play.rust-lang.org/execute" },
  local: { nombre: "Servidor propio (localhost:8080)", url: "http://localhost:8080/execute" },
};

// Dónde se compila. La página no deja escogerlo: siempre usa este.
// Para una emergencia (por ejemplo, si el Playground se cae), cambiar a "local"
// o agregar arriba otro backend con su url y ponerlo aquí.
export const BACKEND_EN_USO = "playground";

// El código del estudiante va primero y el preludio después, para que las
// líneas de los errores coincidan con las del editor.
export function unirConPreludio(codigo, preludio, mundoInicial = []) {
  const filas = mundoInicial.map(([x, y, z, tipo]) => `(${x}, ${y}, ${z}, Bloque::${tipo})`);
  const constante = `const MUNDO_INICIAL: &[(i32, i32, i32, Bloque)] = &[${filas.join(", ")}];`;
  return `${codigo}\n\n${preludio}\n${constante}\n`;
}

export async function ejecutar(codigoCompleto, backend = "playground") {
  const respuesta = await fetch(BACKENDS[backend].url, {
    method: "POST",
    headers: { "Content-Type": "application/json" },
    body: JSON.stringify({
      channel: "stable",
      mode: "debug",
      edition: "2021",
      crateType: "bin",
      tests: false,
      backtrace: false,
      code: codigoCompleto,
    }),
  });
  if (!respuesta.ok) {
    throw new Error(`El servidor respondió ${respuesta.status} ${respuesta.statusText}`);
  }
  const datos = await respuesta.json();
  // Algunas fallas del Playground llegan solo con el campo "error".
  return {
    exito: Boolean(datos.success),
    stdout: datos.stdout ?? "",
    stderr: datos.stderr ?? datos.error ?? "",
  };
}

// Saca los códigos de error del compilador, por ejemplo ["E0384"].
export function codigosDeError(stderr) {
  return [...stderr.matchAll(/error\[(E\d{4})\]/g)].map((m) => m[1]);
}
