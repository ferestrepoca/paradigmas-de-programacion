fn main() {
    for x in 0..64 {
        poner_bloque(x, 0, 0, Bloque::Piedra);
    }
    println!("Listo: 64 bloques en fila");
}
