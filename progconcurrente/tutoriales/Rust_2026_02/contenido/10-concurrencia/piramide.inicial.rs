use std::sync::{Arc, Mutex};
use std::thread;

const LADO: i32 = 16;

// ¿Va un bloque de la pirámide en (x, y, z)?
fn es_piramide(x: i32, y: i32, z: i32) -> bool {
    x >= y && x < LADO - y && z >= y && z < LADO - y
}

fn main() {
    let contador = Arc::new(Mutex::new(0));
    let mut hilos = Vec::new();

    for cuarto in 0..4 {
        let contador = Arc::clone(&contador);
        // TODO: no compila. El hilo usa variables de main.
        hilos.push(thread::spawn(|| {
            let x0 = (cuarto % 2) * LADO / 2;
            let z0 = (cuarto / 2) * LADO / 2;
            for y in 0..LADO / 2 {
                for x in x0..x0 + LADO / 2 {
                    for z in z0..z0 + LADO / 2 {
                        if es_piramide(x, y, z) {
                            poner_bloque(x, y, z, Bloque::Arena);
                            *contador.lock().unwrap() += 1;
                        }
                    }
                }
            }
        }));
    }

    for hilo in hilos {
        hilo.join().unwrap();
    }
    println!("Bloques puestos: {}", contador.lock().unwrap());
}
