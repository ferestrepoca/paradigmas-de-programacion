
// ---------------------------------------------------------------------
// Planos de la isla: cada función dice qué bloque va en cada posición.
// ---------------------------------------------------------------------
type Plano = Vec<(i32, i32, i32, Bloque)>;

/// Espera un instante, para que los hilos se turnen.
#[allow(dead_code)]
fn pausa() {
    std::thread::sleep(std::time::Duration::from_micros(150));
}

#[allow(dead_code)]
mod planos {
    use super::{Bloque, Plano};

    const SUELO: i32 = 18;
    const CENTRO: i32 = 30;
    const RADIO: i32 = 30;

    // Los planos se piensan con la casa en el centro (0, 0); esto los corre a su sitio.
    fn poner(p: &mut Plano, x: i32, y: i32, z: i32, bloque: Bloque) {
        p.push((CENTRO + x, SUELO + y, CENTRO + z, bloque));
    }

    // Todas las posiciones (x, z) que pueden tener algo.
    fn celdas(r: i32) -> impl Iterator<Item = (i32, i32)> {
        (-r..=r).flat_map(move |x| (-r..=r).map(move |z| (x, z)))
    }

    // Distancia al centro de la isla, que es un rombo con las puntas cortadas.
    fn distancia(x: i32, z: i32) -> i32 {
        (x.abs() + z.abs()).max(x.abs().max(z.abs()) + 5)
    }

    // La casa es una cruz: cuatro alas de largo l y mitad de ancho w.
    fn cruz(x: i32, z: i32, l: i32, w: i32) -> bool {
        let (x, z) = (x.abs(), z.abs());
        (x <= l && z <= w) || (x <= w && z <= l)
    }

    fn vecinos(x: i32, z: i32) -> [(i32, i32); 4] {
        [(x + 1, z), (x - 1, z), (x, z + 1), (x, z - 1)]
    }

    // ¿Está justo en la orilla de la cruz?
    fn orilla(x: i32, z: i32, l: i32, w: i32) -> bool {
        cruz(x, z, l, w) && vecinos(x, z).iter().any(|&(a, b)| !cruz(a, b, l, w))
    }

    // Un número que parece al azar pero siempre es el mismo.
    fn azar(x: i32, z: i32) -> i32 {
        (x.wrapping_mul(7349) ^ z.wrapping_mul(9151) ^ (x * z * 31)).rem_euclid(101)
    }

    // Por donde el agua sale de la isla.
    fn canal(x: i32, z: i32) -> bool {
        x + z >= 24 && (9..=15).contains(&(z - x))
    }

    pub fn isla() -> Plano {
        let mut p = Vec::new();
        let capas = [RADIO, RADIO, RADIO - 2, RADIO - 5, RADIO - 9, RADIO - 14, RADIO - 19];
        for d in (1..capas.len()).rev() {
            let hueco = if d + 1 < capas.len() { capas[d + 1] - 1 } else { -1 };
            for (x, z) in celdas(RADIO) {
                let m = distancia(x, z);
                if m <= capas[d] && m > hueco {
                    let bloque = if d <= 3 { Bloque::Cuarzo } else { Bloque::Piedra };
                    poner(&mut p, x, -(d as i32), z, bloque);
                }
            }
        }
        for (x, z) in celdas(RADIO) {
            let m = distancia(x, z);
            if m > RADIO {
                continue;
            }
            let diagonal = (x.abs() - z.abs()).abs() <= 2;
            let interior = x.abs().max(z.abs()) <= 5;
            let piso = if interior {
                Bloque::Madera
            } else if m >= RADIO - 2 || diagonal || cruz(x, z, 14, 7) {
                Bloque::Cuarzo
            } else {
                Bloque::Pasto
            };
            poner(&mut p, x, 0, z, piso);
            if m >= RADIO - 1 && !canal(x, z) {
                poner(&mut p, x, 1, z, Bloque::Cuarzo);
            }
            if piso == Bloque::Pasto && m < RADIO - 4 && !cruz(x, z, 15, 8) && !canal(x, z) {
                match azar(x, z) {
                    0..=16 => poner(&mut p, x, 1, z, Bloque::Flor),
                    17..=22 => poner(&mut p, x, 1, z, Bloque::Hojas),
                    _ => {}
                }
            }
            // Lianas que cuelgan del borde.
            let largo = 3 + azar(x + 3, z - 5) % 10;
            if (m == RADIO || m == RADIO - 3) && azar(z, x) < 42 && !(x > 3 && x < 16 && z > 15) {
                let desde = if m == RADIO { 2 } else { 3 };
                for y in desde..desde + largo {
                    poner(&mut p, x, -y, z, Bloque::Liana);
                }
            }
        }
        // Chorros de lava que caen por debajo.
        for (x, z) in [(21, 4), (14, 11), (-13, 12), (10, -16)] {
            for y in 3..11 {
                poner(&mut p, x, -y, z, Bloque::Lava);
            }
            for (a, b) in vecinos(x, z).into_iter().chain([(x, z)]) {
                poner(&mut p, a, -11, b, Bloque::Cuarzo);
                poner(&mut p, a, -12, b, Bloque::Cuarzo);
            }
        }
        p
    }

    pub fn casa() -> Plano {
        let mut p = Vec::new();
        for (x, z) in celdas(15) {
            // a: qué tan lejos va por el ala; t: qué tan al costado está.
            let (a, t) = (x.abs().max(z.abs()), x.abs().min(z.abs()));
            let balcon = t >= 8 && a <= 10 && a + t <= 19;

            // Primer piso: columnas que se ensanchan hacia arriba.
            for y in 1..=6 {
                let e = (y - 4).max(0);
                let columna = a >= 10 - e && a <= 12 + e && t >= 4 - e && t <= (6 + e).min(7);
                let esquina = a <= 6 && t >= 5;
                if columna && cruz(x, z, 14, 7) {
                    let adorno = a == 12 && t == 5 && (2..=4).contains(&y);
                    poner(&mut p, x, y, z, if adorno { Bloque::Madera } else { Bloque::Cuarzo });
                } else if esquina {
                    poner(&mut p, x, y, z, Bloque::Cuarzo);
                } else if a == 4 && (t >= 2 || y >= 5) {
                    let bloque = if t == 2 && (2..=4).contains(&y) { Bloque::Vidrio } else { Bloque::Madera };
                    poner(&mut p, x, y, z, bloque);
                }
            }
            // Jardinera frente a cada entrada.
            if t >= 8 && a <= 9 {
                poner(&mut p, x, 1, z, Bloque::Flor);
            }

            // Segundo piso.
            if cruz(x, z, 14, 7) {
                poner(&mut p, x, 7, z, Bloque::Cuarzo);
            }
            if balcon {
                let borde = a == 10 || a + t >= 18;
                poner(&mut p, x, 7, z, if borde { Bloque::Hojas } else { Bloque::Cuarzo });
                if borde {
                    poner(&mut p, x, 8, z, Bloque::Cuarzo);
                }
            }
            if orilla(x, z, 13, 6) {
                for y in 8..=11 {
                    let frente = a == 13;
                    let medio = y == 9 || y == 10;
                    let bloque = if medio && ((frente && t <= 2 && t != 1) || (!frente && (7..=8).contains(&a))) {
                        Bloque::Vidrio
                    } else if medio && ((frente && t == 4) || (!frente && (10..=11).contains(&a))) {
                        Bloque::Piedra
                    } else {
                        Bloque::Cuarzo
                    };
                    poner(&mut p, x, y, z, bloque);
                }
            }

            // Terraza con seto.
            let alero = cruz(x, z, 14, 7) || (t >= 8 && a + t <= 16);
            if alero && !cruz(x, z, 9, 3) {
                poner(&mut p, x, 12, z, Bloque::Cuarzo);
            }
            let filo = vecinos(x, z).iter().any(|&(u, v)| {
                let (a, t) = (u.abs().max(v.abs()), u.abs().min(v.abs()));
                !(cruz(u, v, 14, 7) || (t >= 8 && a + t <= 16))
            });
            if alero && filo {
                poner(&mut p, x, 13, z, Bloque::Hojas);
            }

            // Tercer piso.
            if orilla(x, z, 11, 5) {
                for y in 13..=15 {
                    let ventana = y < 15 && (x + z).rem_euclid(3) != 0;
                    poner(&mut p, x, y, z, if ventana { Bloque::Vidrio } else { Bloque::Cuarzo });
                }
            }

            // Faroles colgados.
            if orilla(x, z, 12, 6) && (x + 2 * z).rem_euclid(4) == 0 {
                poner(&mut p, x, 15, z, Bloque::Farol);
            }
            if orilla(x, z, 14, 7) && (x + 2 * z).rem_euclid(5) == 0 {
                poner(&mut p, x, 11, z, Bloque::Farol);
            }
            if t == 8 && (a == 8 || a == 10) || (a == 8 && t <= 6 && t % 3 == 0 && t > 0) {
                poner(&mut p, x, 6, z, Bloque::Farol);
            }
        }
        p
    }

    pub fn techo() -> Plano {
        let mut p = Vec::new();
        for (x, z) in celdas(13) {
            if !cruz(x, z, 13, 7) {
                continue;
            }
            let (a, t) = (x.abs().max(z.abs()), x.abs().min(z.abs()));
            let alto = 7 - t;
            let punta = a >= 12;
            let teja = if punta || alto == 0 { Bloque::Cuarzo } else { Bloque::Teja };
            poner(&mut p, x, 16 + alto, z, teja);
            if punta && alto > 0 {
                poner(&mut p, x, 15 + alto, z, Bloque::Cuarzo);
            }
            if a == 13 {
                poner(&mut p, x, 17 + alto, z, Bloque::Cuarzo);
            }
            if a == 11 {
                for y in 16..16 + alto {
                    let ventana = t == 0 && (y == 18 || y == 19);
                    poner(&mut p, x, y, z, if ventana { Bloque::Vidrio } else { Bloque::Piedra });
                }
            }
            if a == 12 && t <= 5 {
                poner(&mut p, x, 16, z, Bloque::Hojas);
            }
        }
        // La bandera de Colombia.
        for y in 24..=34 {
            poner(&mut p, 0, y, 0, Bloque::Poste);
        }
        for (y, bloque) in [(34, Bloque::Amarillo), (33, Bloque::Amarillo), (32, Bloque::Azul), (31, Bloque::Rojo)] {
            for x in 1..=6 {
                poner(&mut p, x, y, 0, bloque);
            }
        }
        p
    }

    pub fn cascada() -> Plano {
        let mut p = Vec::new();
        for (x, z) in celdas(RADIO) {
            let lago = (x - 5).pow(2) + (z - 20).pow(2) <= 5;
            if (lago || canal(x, z)) && distancia(x, z) <= RADIO {
                poner(&mut p, x, 0, z, Bloque::Agua);
            }
        }
        for y in (1 - SUELO..=0).rev() {
            for (x, z) in [(11, 20), (10, 21), (9, 22), (8, 23), (11, 21), (10, 22), (9, 23)] {
                poner(&mut p, x, y, z, Bloque::Agua);
            }
        }
        for (x, z) in celdas(RADIO + 2) {
            let d = (x - 11).pow(2) + (z - 23).pow(2);
            if d <= 42 {
                poner(&mut p, x, -SUELO, z, if d > 30 { Bloque::Arena } else { Bloque::Agua });
            }
        }
        p
    }

    // Noche de velitas.
    pub fn velitas() -> Plano {
        let mut p = Vec::new();
        for (x, z) in celdas(RADIO + 2) {
            let m = distancia(x, z);
            let agua = canal(x, z) || (x - 5).pow(2) + (z - 20).pow(2) <= 8;
            let camino = (x.abs() - z.abs()).abs() == 3;
            let anillo = m == RADIO - 4 && x.rem_euclid(2) == 0;
            let casa = orilla(x, z, 16, 9) && (x + z).rem_euclid(2) == 0;
            if m <= RADIO - 4 && !cruz(x, z, 14, 7) && !agua && (camino || anillo || casa) {
                poner(&mut p, x, 1, z, Bloque::Vela);
            }
            if m == RADIO - 1 && x.rem_euclid(2) == 0 && !canal(x, z) {
                poner(&mut p, x, 2, z, Bloque::Vela);
            }
            let d = (x - 11).pow(2) + (z - 23).pow(2);
            if d > 30 && d <= 42 && (x + z).rem_euclid(2) == 0 {
                poner(&mut p, x, 1 - SUELO, z, Bloque::Vela);
            }
        }
        p
    }

    /// Por dónde camina el personaje hasta la casa.
    pub fn camino() -> Vec<(i32, i32, i32)> {
        [(13, 13), (11, 11), (10, 7), (7, 7)].map(|(x, z)| (CENTRO + x, SUELO + 1, CENTRO + z)).to_vec()
    }
}
