fn main() {
    for x in 0..16 {
        for z in 0..16 {
            let bloque = if (x + z) % 2 == 0 { Bloque::Nieve } else { Bloque::Piedra };
            poner_bloque(x, 0, z, bloque);
        }
    }
}
