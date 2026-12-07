const ALTURA: i32 = 10;

fn main() {
    let mut y = 0;
    while y < ALTURA {
        poner_bloque(0, y, 0, Bloque::Piedra);
        y += 1;
    }
    println!("Torre de {} bloques", ALTURA);
}
