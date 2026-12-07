fn main() {
    for x in 0..10 {
        let mut y = 20;
        let suelo = loop {
            if bloque_en(x, y, 4).is_some() {
                break y + 1; // se para encima del bloque
            }
            y -= 1;
        };
        mover_personaje(x, suelo, 4);
        println!("En x = {} el suelo está en y = {}", x, suelo);
    }
}
