#[derive(Debug, Clone, Copy)]
struct Pos {
    x: i32,
    y: i32,
    z: i32,
}

impl Pos {
    fn new(x: i32, y: i32, z: i32) -> Pos {
        Pos { x, y, z }
    }

    fn mover(&self, dx: i32, dy: i32, dz: i32) -> Pos {
        Pos {
            x: self.x + dx,
            y: self.y + dy,
            z: self.z + dz,
        }
    }
}

fn poner(pos: Pos, bloque: Bloque) {
    poner_bloque(pos.x, pos.y, pos.z, bloque);
}

// Casa de 5 × 5: piso y techo de madera, paredes de ladrillo y una puerta.
fn casa(esquina: Pos) {
    for dx in 0..5 {
        for dz in 0..5 {
            poner(esquina.mover(dx, 0, dz), Bloque::Madera);
            poner(esquina.mover(dx, 4, dz), Bloque::Madera);
            let es_borde = dx == 0 || dx == 4 || dz == 0 || dz == 4;
            if es_borde {
                for dy in 1..4 {
                    let es_puerta = dx == 2 && dz == 0 && dy < 3;
                    if !es_puerta {
                        poner(esquina.mover(dx, dy, dz), Bloque::Ladrillo);
                    }
                }
            }
        }
    }
}

fn main() {
    casa(Pos::new(0, 0, 0));
    casa(Pos::new(8, 0, 0));
    casa(Pos::new(0, 0, 8));
}
