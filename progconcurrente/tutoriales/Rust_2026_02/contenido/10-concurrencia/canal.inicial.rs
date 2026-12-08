use std::sync::mpsc;
use std::thread;

// Las posiciones del muro número `muro` (0 a 3) de una torre de 6 × 6 y 8 de alto.
fn posiciones_del_muro(muro: i32) -> Vec<(i32, i32, i32)> {
    let mut lista = Vec::new();
    for y in 0..8 {
        for i in 0..6 {
            let (x, z) = match muro {
                0 => (i, 0),
                1 => (5, i),
                2 => (i, 5),
                _ => (0, i),
            };
            lista.push((x, y, z));
        }
    }
    lista
}

fn main() {
    let (tx, rx) = mpsc::channel::<(i32, i32, i32)>();
    let mut hilos = Vec::new();

    for muro in 0..4 {
        // TODO: en vez de poner los bloques aquí, manda cada posición por el canal.
        hilos.push(thread::spawn(move || {
            for (x, y, z) in posiciones_del_muro(muro) {
                poner_bloque(x, y, z, Bloque::Ladrillo);
            }
        }));
    }

    // TODO: recibe las posiciones en main y pon los bloques aquí.

    for hilo in hilos {
        hilo.join().unwrap();
    }
}
