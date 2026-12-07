trait Estructura {
    fn construir(&self, x: i32, z: i32);

    fn nombre(&self) -> String {
        "estructura".to_string()
    }
}

struct Torre {
    alto: i32,
}

struct Arbol {
    alto: i32,
}

struct Piramide {
    lado: i32,
}

impl Estructura for Torre {
    fn construir(&self, x: i32, z: i32) {
        for y in 0..self.alto {
            poner_bloque(x, y, z, Bloque::Piedra);
        }
    }

    fn nombre(&self) -> String {
        format!("torre de {}", self.alto)
    }
}

impl Estructura for Arbol {
    fn construir(&self, x: i32, z: i32) {
        for y in 0..self.alto {
            poner_bloque(x, y, z, Bloque::Madera);
        }
        for y in self.alto..self.alto + 2 {
            for dx in -1..=1 {
                for dz in -1..=1 {
                    poner_bloque(x + dx, y, z + dz, Bloque::Hojas);
                }
            }
        }
    }
}

// TODO: no compila. Falta el método construir.
impl Estructura for Piramide {}

fn main() {
    let cosas: Vec<(i32, i32, Box<dyn Estructura>)> = vec![
        (0, 3, Box::new(Torre { alto: 6 })),
        (9, 3, Box::new(Arbol { alto: 5 })),
        (16, 0, Box::new(Piramide { lado: 7 })),
    ];
    for (x, z, cosa) in &cosas {
        cosa.construir(*x, *z);
        println!("Construí una {} en x = {}", cosa.nombre(), x);
    }
}
