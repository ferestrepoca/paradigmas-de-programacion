use std::thread;

// La altura baja con la distancia al centro (8, 8).
fn altura_en(x: i32, z: i32) -> i32 {
    let distancia = (x - 8) * (x - 8) + (z - 8) * (z - 8);
    (8 - distancia / 10).max(1)
}

fn main() {
    // TODO: los 4 hilos quieren guardar en el mismo Vec. Compártelo.
    let mut columnas: Vec<(i32, i32, i32)> = Vec::new();
    let mut hilos = Vec::new();

    for h in 0..4 {
        hilos.push(thread::spawn(move || {
            for x in h * 4..h * 4 + 4 {
                for z in 0..16 {
                    columnas.push((x, z, altura_en(x, z)));
                }
            }
        }));
    }
    for hilo in hilos {
        hilo.join().unwrap();
    }

    for (x, z, altura) in columnas {
        for y in 0..altura {
            let bloque = if y == altura - 1 { Bloque::Pasto } else { Bloque::Tierra };
            poner_bloque(x, y, z, bloque);
        }
    }
}
