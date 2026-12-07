// Personaje cuadrado. Su piel son cinco PNG en personaje/ que se pueden cambiar.
import * as THREE from "three";

const cargador = new THREE.TextureLoader();

function material(nombre) {
  const t = cargador.load(`personaje/${nombre}.png`);
  t.magFilter = THREE.NearestFilter;
  t.colorSpace = THREE.SRGBColorSpace;
  return new THREE.MeshLambertMaterial({ map: t });
}

// Una caja de ancho x alto x fondo, colgada desde arriba (para que gire como un brazo).
function parte(ancho, alto, fondo, materiales) {
  const geometria = new THREE.BoxGeometry(ancho, alto, fondo);
  geometria.translate(0, -alto / 2, 0);
  return new THREE.Mesh(geometria, materiales);
}

export class Personaje {
  constructor() {
    const cabeza = material("cabeza");
    // Orden de caras: +x, -x, +y, -y, +z, -z. La cara mira hacia +z.
    this.cabeza = parte(0.5, 0.5, 0.5, [cabeza, cabeza, cabeza, cabeza, material("cara"), cabeza]);
    this.cabeza.position.y = 1.75;
    const torso = parte(0.5, 0.75, 0.25, material("torso"));
    torso.position.y = 1.25;
    const brazo = material("brazo");
    const pierna = material("pierna");
    this.brazos = [parte(0.25, 0.75, 0.25, brazo), parte(0.25, 0.75, 0.25, brazo)];
    this.piernas = [parte(0.25, 0.75, 0.25, pierna), parte(0.25, 0.75, 0.25, pierna)];
    this.brazos.forEach((b, i) => b.position.set(i ? 0.375 : -0.375, 1.25, 0));
    this.piernas.forEach((p, i) => p.position.set(i ? 0.125 : -0.125, 0.5, 0));

    this.grupo = new THREE.Group();
    this.grupo.add(this.cabeza, torso, ...this.brazos, ...this.piernas);
    this.grupo.visible = false;
    this.destino = null;
    this.paso = 0;
  }

  // Lo pone de una vez en una posición (o lo esconde si es null).
  ubicar(pos) {
    this.grupo.visible = Boolean(pos);
    this.destino = null;
    if (pos) this.grupo.position.set(pos.x, pos.y - 0.5, pos.z);
  }

  caminarA({ x, y, z }) {
    if (!this.grupo.visible) return this.ubicar({ x, y, z });
    this.destino = new THREE.Vector3(x, y - 0.5, z);
  }

  animar(segundos) {
    if (!this.destino) return;
    const falta = this.destino.clone().sub(this.grupo.position);
    const avance = Math.min(falta.length(), segundos * 6);
    if (falta.length() < 0.01) {
      this.destino = null;
      this.balancear(0);
      return;
    }
    this.grupo.rotation.y = Math.atan2(falta.x, falta.z);
    this.grupo.position.add(falta.setLength(avance));
    this.paso += segundos * 10;
    this.balancear(Math.sin(this.paso) * 0.6);
  }

  balancear(angulo) {
    this.brazos[0].rotation.x = this.piernas[1].rotation.x = angulo;
    this.brazos[1].rotation.x = this.piernas[0].rotation.x = -angulo;
  }
}
