import { exactamente } from "../../js/verificar.js";

// Piedras sueltas en un piso de 10 × 10: donde (3x + 7z) % 5 == 0.
function hayPiedra(x, z) {
  return (3 * x + 7 * z) % 5 === 0;
}

function piedras() {
  const lista = [];
  for (let x = 0; x < 10; x++)
    for (let z = 0; z < 10; z++) if (hayPiedra(x, z)) lista.push([x, 0, z, "Piedra"]);
  return lista;
}

function pisoCompleto() {
  const lista = [];
  for (let x = 0; x < 10; x++)
    for (let z = 0; z < 10; z++) lista.push([x, 0, z, hayPiedra(x, z) ? "Piedra" : "Arena"]);
  return lista;
}

export default {
  titulo: "Errores con Result y ?",
  minutos: 3,
  nivel: "Intermedio",

  teoria: [
    {
      titulo: "El error es parte del tipo",
      texto: `
        <p>Rust no tiene excepciones. Una función que puede fallar devuelve <code>Result&lt;T, E&gt;</code>: <code>Ok(valor)</code> o <code>Err(error)</code>. Quien la llama no puede usar el valor sin decidir qué hacer con el error.</p>
        <p>El operador <code>?</code> devuelve el error de una vez si lo hay, y si no, saca el valor. <code>unwrap()</code> y <code>expect()</code> detienen el programa si hay error; sirven para pruebas.</p>`,
      codigo: String.raw`fn fabricar(inv: &mut Inventario) -> Result<Pico, String> {
    let palos = inv.sacar("palo", 2)?;    // si falla, sale aquí
    let piedras = inv.sacar("piedra", 3)?;
    Ok(Pico::nuevo(palos, piedras))
}

match fabricar(&mut inventario) {
    Ok(pico) => println!("¡Hiciste un {:?}!", pico),
    Err(falta) => println!("No se pudo: {}", falta),
}`,
    },
  ],

  retos: [
    {
      id: "colocar",
      titulo: "Poner bloques solo donde hay aire",
      enVivo: false,
      archivo: "colocar",
      mundoInicial: piedras(),
      enunciado: `En el piso de 10 × 10 ya hay piedras sueltas. Queremos llenar el resto con <b>arena</b> sin tapar ninguna piedra. Completa <code>colocar</code> para que devuelva un <code>Err</code> si la posición está ocupada (usa <code>bloque_en</code>, que devuelve <code>Option</code>) y solo ponga el bloque si hay aire. El programa debe imprimir cuántas posiciones estaban ocupadas.`,
      pistas: [
        "<code>bloque_en(x, y, z)</code> devuelve <code>Some(bloque)</code> si hay algo y <code>None</code> si hay aire.",
        "Con <code>if let Some(b) = bloque_en(x, y, z) { return Err(...); }</code> sales de la función antes de poner el bloque.",
        "<code>if let Some(b) = bloque_en(x, y, z) { return Err(format!(\"({x}, {y}, {z}) ya tiene {:?}\", b)); }</code>",
      ],
      camara: { objetivo: [5, 0, 5], posicion: [-6, 12, 18] },
      verificar(mundo, salida) {
        const forma = exactamente(mundo, pisoCompleto());
        if (forma) return forma;
        const ocupadas = piedras().length;
        if (!salida.includes(`Posiciones ocupadas: ${ocupadas}`))
          return `El programa debería imprimir "Posiciones ocupadas: ${ocupadas}".`;
        return null;
      },
    },
  ],
};
