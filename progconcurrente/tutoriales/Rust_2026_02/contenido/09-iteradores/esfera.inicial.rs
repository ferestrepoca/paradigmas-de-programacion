const RADIO: i32 = 6;
const ANCHO: i32 = 16; // la caja va de 0 a ANCHO en x y en z
const ALTO: i32 = 12; // y de 0 a ALTO en y

fn main() {
    let centro = (8, 6, 8);

    // TODO: quédate solo con las posiciones a distancia <= RADIO del centro.
    let posiciones: Vec<(i32, i32, i32)> = (0..=ANCHO)
        .flat_map(|x| (0..=ALTO).flat_map(move |y| (0..=ANCHO).map(move |z| (x, y, z))))
        .collect();

    for &(x, y, z) in &posiciones {
        poner_bloque(x, y, z, Bloque::Nieve);
    }
    println!("Centro: {:?}", centro);
    println!("Bloques en la esfera: {}", posiciones.len());
}
