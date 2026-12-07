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
        let tx = tx.clone();
        hilos.push(thread::spawn(move || {
            for posicion in posiciones_del_muro(muro) {
                tx.send(posicion).unwrap();
            }
        }));
    }

    // Si no soltamos el tx original, el for de abajo nunca termina.
    drop(tx);
    for (x, y, z) in rx {
        poner_bloque(x, y, z, Bloque::Ladrillo);
    }

    for hilo in hilos {
        hilo.join().unwrap();
    }
}
