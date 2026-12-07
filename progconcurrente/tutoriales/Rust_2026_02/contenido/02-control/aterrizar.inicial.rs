fn main() {
    for x in 0..10 {
        // TODO: busca con un loop la altura del suelo en (x, ?, 4),
        // bajando desde y = 20, y devuélvela con break.
        let suelo = 20;
        mover_personaje(x, suelo, 4);
    }
}
