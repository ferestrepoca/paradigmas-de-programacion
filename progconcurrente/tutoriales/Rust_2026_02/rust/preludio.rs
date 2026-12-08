// ---------------------------------------------------------------------
// Preludio del tutorial. La página pega este código DESPUÉS del programa
// del estudiante, así los números de línea de los errores no cambian.
// Cada acción sobre el mundo se imprime como una línea que empieza con
// "@@", y la página la lee para dibujar el bloque.
// ---------------------------------------------------------------------

#[allow(dead_code)]
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
enum Bloque {
    Pasto,
    Tierra,
    Piedra,
    Arena,
    Agua,
    Madera,
    Hojas,
    Vidrio,
    Ladrillo,
    Oro,
    Nieve,
    Lava,
    // Los del ejercicio final.
    Cuarzo,
    Teja,
    Amarillo,
    Azul,
    Rojo,
    Liana,
    Flor,
    Poste,
    Farol,
    Vela,
}

/// Pone un bloque en (x, y, z). Si ya había uno, lo reemplaza.
#[allow(dead_code)]
fn poner_bloque(x: i32, y: i32, z: i32, bloque: Bloque) {
    preludio::cambiar(x, y, z, Some(bloque));
}

/// Quita el bloque de (x, y, z) y deja aire.
#[allow(dead_code)]
fn quitar_bloque(x: i32, y: i32, z: i32) {
    preludio::cambiar(x, y, z, None);
}

/// Dice qué bloque hay en (x, y, z). Devuelve None si hay aire.
#[allow(dead_code)]
fn bloque_en(x: i32, y: i32, z: i32) -> Option<Bloque> {
    preludio::consultar(x, y, z)
}

/// Lleva al personaje a (x, y, z).
#[allow(dead_code)]
fn mover_personaje(x: i32, y: i32, z: i32) {
    preludio::mover(x, y, z);
}

#[allow(dead_code)]
mod preludio {
    use super::Bloque;
    use std::collections::HashMap;
    use std::sync::{Mutex, MutexGuard, OnceLock};

    // Tope de acciones, para que un ciclo enorme no cuelgue la página.
    const LIMITE_ACCIONES: u32 = 20_000;

    struct Estado {
        bloques: HashMap<(i32, i32, i32), Bloque>,
        acciones: u32,
    }

    // El mundo vive detrás de un Mutex, así varios hilos pueden usarlo.
    fn estado() -> MutexGuard<'static, Estado> {
        static ESTADO: OnceLock<Mutex<Estado>> = OnceLock::new();
        let mutex = ESTADO.get_or_init(|| {
            let mut bloques = HashMap::new();
            for &(x, y, z, bloque) in super::MUNDO_INICIAL {
                bloques.insert((x, y, z), bloque);
            }
            Mutex::new(Estado { bloques, acciones: 0 })
        });
        mutex.lock().unwrap_or_else(|e| e.into_inner())
    }

    // 0 es el hilo principal; 1, 2, 3... los hilos en el orden en que se crearon.
    fn numero_hilo() -> u64 {
        let texto = format!("{:?}", std::thread::current().id()); // "ThreadId(3)"
        let numero = texto.trim_start_matches("ThreadId(").trim_end_matches(')');
        numero.parse::<u64>().unwrap_or(1) - 1
    }

    fn contar_accion(estado: &mut Estado) {
        estado.acciones += 1;
        if estado.acciones > LIMITE_ACCIONES {
            println!("@@ limite {}", LIMITE_ACCIONES);
            std::process::exit(0);
        }
    }

    pub fn cambiar(x: i32, y: i32, z: i32, bloque: Option<Bloque>) {
        let mut estado = estado();
        contar_accion(&mut estado);
        let hilo = numero_hilo();
        match bloque {
            Some(b) => {
                estado.bloques.insert((x, y, z), b);
                println!("@@ poner {} {} {} {:?} {}", x, y, z, b, hilo);
            }
            None => {
                estado.bloques.remove(&(x, y, z));
                println!("@@ quitar {} {} {} {}", x, y, z, hilo);
            }
        }
    }

    pub fn consultar(x: i32, y: i32, z: i32) -> Option<Bloque> {
        estado().bloques.get(&(x, y, z)).copied()
    }

    pub fn mover(x: i32, y: i32, z: i32) {
        let mut estado = estado();
        contar_accion(&mut estado);
        println!("@@ personaje {} {} {}", x, y, z);
    }
}
