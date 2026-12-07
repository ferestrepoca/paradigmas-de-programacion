fn main() {
    let mut alturas = vec![3, 5, 2, 6, 4];

    // TODO: no compila. Se cambia el Vec mientras alguien lo está leyendo.
    let alta = &alturas[3];
    alturas.push(7);

    for (x, alto) in alturas.iter().enumerate() {
        for y in 0..*alto {
            poner_bloque(x as i32, y, 0, Bloque::Piedra);
        }
    }
    poner_bloque(3, *alta, 0, Bloque::Oro);
}
