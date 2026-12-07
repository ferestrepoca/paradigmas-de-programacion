fn main() {
    // TODO: este for pone solo la fila de abajo.
    // Agrega otro for para que el muro tenga 6 de alto.
    for x in 0..16 {
        poner_bloque(x, 0, 0, Bloque::Ladrillo);
    }
}
