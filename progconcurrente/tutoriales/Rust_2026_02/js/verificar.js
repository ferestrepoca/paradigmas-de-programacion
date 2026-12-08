// Ayudas para los verificadores de los retos. Cada una devuelve null si el
// mundo está bien, o un texto que dice qué falta.

// El mundo debe tener exactamente estos bloques: ni más, ni menos, ni de otro tipo.
// "esperados" es una lista de [x, y, z, tipo].
export function exactamente(mundo, esperados) {
  for (const [x, y, z, tipo] of esperados) {
    const hay = mundo.en(x, y, z);
    if (hay === null) return `Falta un bloque de ${tipo} en (${x}, ${y}, ${z}).`;
    if (hay !== tipo) return `En (${x}, ${y}, ${z}) hay ${hay}, pero debería haber ${tipo}.`;
  }
  const sobran = mundo.total - esperados.length;
  if (sobran > 0) return `Sobran ${sobran} bloques que no hacen parte de la figura.`;
  return null;
}

// Arma la lista de bloques de una caja llena entre dos esquinas (incluidas).
export function caja([x1, y1, z1], [x2, y2, z2], tipo) {
  const lista = [];
  for (let x = Math.min(x1, x2); x <= Math.max(x1, x2); x++)
    for (let y = Math.min(y1, y2); y <= Math.max(y1, y2); y++)
      for (let z = Math.min(z1, z2); z <= Math.max(z1, z2); z++)
        lista.push([x, y, z, tipo]);
  return lista;
}
