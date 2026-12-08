// Pone el bloque solo si en (x, y, z) hay aire.
fn colocar(x: i32, y: i32, z: i32, bloque: Bloque) -> Result<(), String> {
    // TODO: si ya hay un bloque en (x, y, z), devuelve un Err con un mensaje
    // y no pongas nada. Ahora mismo tapa las piedras.
    poner_bloque(x, y, z, bloque);
    Ok(())
}

fn main() {
    let mut ocupadas = 0;
    for x in 0..10 {
        for z in 0..10 {
            match colocar(x, 0, z, Bloque::Arena) {
                Ok(()) => {}
                Err(mensaje) => {
                    println!("{}", mensaje);
                    ocupadas += 1;
                }
            }
        }
    }
    println!("Posiciones ocupadas: {}", ocupadas);
}
