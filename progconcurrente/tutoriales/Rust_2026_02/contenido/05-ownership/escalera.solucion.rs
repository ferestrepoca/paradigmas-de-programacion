#[derive(Debug, Clone, Copy)]
struct Pos {
    x: i32,
    y: i32,
    z: i32,
}

fn construir(posiciones: &[Pos], bloque: Bloque) {
    for p in posiciones {
        poner_bloque(p.x, p.y, p.z, bloque);
    }
}

fn main() {
    let mut camino = Vec::new();
    for i in 0..10 {
        camino.push(Pos { x: i, y: i, z: 0 });
    }

    construir(&camino, Bloque::Piedra);

    for p in camino {
        poner_bloque(p.x, p.y + 1, p.z, Bloque::Oro);
    }
}
