enum Capa {
    Superficie,
    Suelo,
    Roca,
    Lava,
}

fn bloque_de(capa: Capa) -> Bloque {
    match capa {
        Capa::Superficie => Bloque::Pasto,
        Capa::Suelo => Bloque::Tierra,
        Capa::Roca => Bloque::Piedra,
        Capa::Lava => Bloque::Lava,
    }
}

fn capa_por_altura(y: i32) -> Capa {
    match y {
        0 => Capa::Lava,
        1..=3 => Capa::Roca,
        4..=5 => Capa::Suelo,
        _ => Capa::Superficie,
    }
}

fn main() {
    for x in 0..8 {
        for z in 0..8 {
            for y in 0..7 {
                poner_bloque(x, y, z, bloque_de(capa_por_altura(y)));
            }
        }
    }
}
