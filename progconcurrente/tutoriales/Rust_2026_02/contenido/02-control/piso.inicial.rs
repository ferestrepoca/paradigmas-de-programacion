fn main() {
    for x in 0..16 {
        // TODO: recorre también z de 0 a 15 y elige el bloque con un if:
        // nieve si x + z es par, piedra si es impar.
        poner_bloque(x, 0, 0, Bloque::Piedra);
    }
}
