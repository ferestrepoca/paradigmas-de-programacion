use std::sync::{Arc, Mutex};
use std::thread;

#[derive(Clone, Copy)]
enum Parte {
    Casa,
    Techo,
    Cascada,
    Velitas,
}

// El plano dice qué bloques van en cada parte de la isla.
fn plano_de(parte: Parte) -> Plano {
    match parte {
        Parte::Casa => planos::casa(),
        Parte::Techo => planos::techo(),
        Parte::Velitas => planos::velitas(),
    }
}

// Pone, uno por uno, los bloques de un plano.
fn construir(plano: Plano) {
    for b in plano {
        poner_bloque(b.0, b.1, b.2, b.3);
        pausa();
    }
}

fn main() {
    let bloques = 0;

    // Primero, la isla flotante.
    let isla = planos::isla();
    construir(isla);
    bloques += isla.len();

    // Después, cuatro hilos construyen el resto al mismo tiempo.
    let contador = Arc::new(Mutex::new(bloques));
    let mut hilos = Vec::new();
    for parte in [Parte::Casa, Parte::Techo, Parte::Cascada, Parte::Velitas] {
        hilos.push(thread::spawn(move || {
            let plano = plano_de(parte);
            construir(plano);
            *contador.lock().unwrap() += plano.len();
        }));
    }
    for hilo in hilos {
    }
    println!("Bloques puestos: {}", contador.lock().unwrap());

    // Al final, el personaje camina hasta la casa.
    for (x, y, z) in planos::camino() {
        mover_personaje(x, y, z);
    }
}
