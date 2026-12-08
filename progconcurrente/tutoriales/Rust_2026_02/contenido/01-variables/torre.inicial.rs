const ALTURA: i32 = 10;

fn main() {
    // TODO: este código no compila. Arréglalo para que la torre
    // llegue a ALTURA bloques de piedra.
    let y = 0;
    while y < ALTURA {
        poner_bloque(0, y, 0, Bloque::Piedra);
        y += 1;
    }
    println!("Torre de {} bloques", ALTURA);
}
