// El mundo 3D: bloques con texturas, cámara que se rota, cuadrícula, ejes y
// las coordenadas del bloque bajo el mouse. Hay una sola escena para toda la
// página; cada reto la "monta" en su panel cuando se muestra.
import * as THREE from "three";
import { OrbitControls } from "three/addons/OrbitControls.js";
import { Mundo } from "./mundo.js";
import { Personaje } from "./personaje.js";

// Textura de cada cara: [arriba, lados, abajo]. Los nombres son archivos de texturas/.
const CARAS = {
  Pasto: ["pasto_arriba", "pasto_lado", "tierra"],
  Madera: ["madera_arriba", "madera_lado", "madera_arriba"],
};
// Bloques que no llenan todo el cubo: [ancho, alto]. Se apoyan en el piso.
const DELGADOS = { Liana: [0.45, 1], Flor: [0.35, 0.45], Poste: [0.25, 1], Farol: [0.4, 0.5], Vela: [0.26, 0.5] };
const TEXTURAS = { Liana: "hojas", Flor: "blanco", Vela: "blanco", Farol: "blanco", Poste: "piedra" };
// Estos se tiñen según la posición, para que salgan de varios colores.
const VARIOS_COLORES = {
  Flor: ["#e0403a", "#ffd23f", "#f7f7ff", "#c77dff", "#ff8fc7"],
  Vela: ["#ff6b5e", "#fff4d6", "#ffd84d", "#6fb7ff", "#7de07a", "#ff9ad5"],
  Farol: ["#ffb347"],
};
const CON_LUZ = { Vela: 0.3, Farol: 0 }; // a qué altura del bloque brilla
const TRANSPARENTES = ["Agua", "Vidrio", "Hojas"];
export const COLORES_HILO = ["#ffffff", "#ff5c5c", "#4fc3ff", "#7dff6a", "#ffd23f", "#d77dff", "#ff9a3c", "#3cffd2"];

const cargador = new THREE.TextureLoader();
const texturas = {};

function textura(nombre) {
  if (!texturas[nombre]) {
    const t = cargador.load(`texturas/${nombre}.png`);
    t.magFilter = THREE.NearestFilter; // pixelado, sin suavizar
    t.colorSpace = THREE.SRGBColorSpace;
    texturas[nombre] = t;
  }
  return texturas[nombre];
}

// Seis materiales en el orden de las caras de BoxGeometry: +x, -x, +y, -y, +z, -z.
function materialesDe(tipo) {
  const [arriba, lado, abajo] = CARAS[tipo] ?? Array(3).fill(TEXTURAS[tipo] ?? tipo.toLowerCase());
  const crear = (nombre) =>
    new THREE.MeshLambertMaterial({
      map: textura(nombre),
      transparent: tipo === "Agua",
      opacity: tipo === "Agua" ? 0.8 : 1,
      alphaTest: ["Vidrio", "Hojas", "Liana"].includes(tipo) ? 0.5 : 0,
      emissive: { Lava: 0x662200, Farol: 0xaa5500, Vela: 0x332211 }[tipo] ?? 0x000000,
    });
  const [a, l, b] = [crear(arriba), crear(lado), crear(abajo)];
  return [l, l, a, b, l, l];
}

function geometriaDe(tipo) {
  if (!DELGADOS[tipo]) return new THREE.BoxGeometry(1, 1, 1);
  const [ancho, alto] = DELGADOS[tipo];
  return new THREE.BoxGeometry(ancho, alto, ancho).translate(0, alto / 2 - 0.5, 0);
}

// Cielo de atardecer para la noche de velitas.
function cieloDeNoche() {
  const lienzo = document.createElement("canvas");
  lienzo.width = 2;
  lienzo.height = 256;
  const ctx = lienzo.getContext("2d");
  const degradado = ctx.createLinearGradient(0, 0, 0, 256);
  [["#1d2a5c", 0], ["#4a5596", 0.4], ["#b184b8", 0.75], ["#f0b3a5", 1]].forEach(([c, p]) => degradado.addColorStop(p, c));
  ctx.fillStyle = degradado;
  ctx.fillRect(0, 0, 2, 256);
  const t = new THREE.CanvasTexture(lienzo);
  t.colorSpace = THREE.SRGBColorSpace;
  return t;
}

// El brillo de las velas: un punto redondo que se desvanece.
function crearBrillo() {
  const lienzo = document.createElement("canvas");
  lienzo.width = lienzo.height = 64;
  const ctx = lienzo.getContext("2d");
  const degradado = ctx.createRadialGradient(32, 32, 0, 32, 32, 32);
  [["rgba(255,250,215,1)", 0], ["rgba(255,205,95,0.95)", 0.14], ["rgba(255,140,40,0.32)", 0.32], ["rgba(255,110,20,0)", 1]]
    .forEach(([c, p]) => degradado.addColorStop(p, c));
  ctx.fillStyle = degradado;
  ctx.fillRect(0, 0, 64, 64);
  const material = new THREE.PointsMaterial({
    map: new THREE.CanvasTexture(lienzo), size: 2, transparent: true, depthWrite: false, blending: THREE.AdditiveBlending,
  });
  const puntos = new THREE.Points(new THREE.BufferGeometry(), material);
  puntos.frustumCulled = false;
  puntos.renderOrder = 2;
  puntos.visible = false;
  return puntos;
}

function etiqueta(texto, color) {
  const lienzo = document.createElement("canvas");
  lienzo.width = lienzo.height = 64;
  const ctx = lienzo.getContext("2d");
  ctx.fillStyle = color;
  ctx.font = "bold 48px sans-serif";
  ctx.textAlign = "center";
  ctx.textBaseline = "middle";
  ctx.fillText(texto, 32, 32);
  const sprite = new THREE.Sprite(new THREE.SpriteMaterial({ map: new THREE.CanvasTexture(lienzo) }));
  sprite.scale.set(1.5, 1.5, 1.5);
  return sprite;
}

function ejes() {
  const grupo = new THREE.Group();
  const datos = [["x", "#ff5555", [1, 0, 0]], ["y", "#55ff55", [0, 1, 0]], ["z", "#5599ff", [0, 0, 1]]];
  for (const [nombre, color, [dx, dy, dz]] of datos) {
    const largo = 12;
    const puntos = [new THREE.Vector3(0, 0, 0), new THREE.Vector3(dx * largo, dy * largo, dz * largo)];
    const linea = new THREE.Line(new THREE.BufferGeometry().setFromPoints(puntos), new THREE.LineBasicMaterial({ color }));
    const texto = etiqueta(nombre, color);
    texto.position.set(dx * (largo + 1), dy * (largo + 1), dz * (largo + 1));
    grupo.add(linea, texto);
  }
  grupo.position.set(-0.5, -0.49, -0.5); // desde la esquina del bloque (0, 0, 0)
  return grupo;
}

export class Escena {
  constructor() {
    this.renderer = new THREE.WebGLRenderer({ antialias: true });
    this.renderer.setPixelRatio(window.devicePixelRatio);
    this.scene = new THREE.Scene();
    this.cielos = { dia: new THREE.Color("#9fd3f5"), noche: cieloDeNoche() };
    this.scene.background = this.cielos.dia;
    this.camera = new THREE.PerspectiveCamera(50, 1, 0.1, 1000);
    this.controles = new OrbitControls(this.camera, this.renderer.domElement);
    this.controles.enableDamping = true;

    this.ambiente = new THREE.HemisphereLight(0xffffff, 0x667788, 2.2);
    this.sol = new THREE.DirectionalLight(0xffffff, 1.4);
    this.sol.position.set(30, 60, 20);
    this.brillo = crearBrillo();
    this.scene.add(this.ambiente, this.sol, this.brillo);

    const cuadricula = new THREE.GridHelper(96, 96, 0x335566, 0x6a8fa8);
    cuadricula.position.set(31.5, -0.5, 31.5);
    this.guias = new THREE.Group();
    this.guias.add(cuadricula, ejes());
    this.scene.add(this.guias);

    this.capas = {}; // tipo -> { mesh, bloques }
    this.personaje = new Personaje();
    this.scene.add(this.personaje.grupo);

    this.mundo = new Mundo();
    this.cola = [];
    this.velocidad = 80; // bloques por segundo
    this.colorPorHilo = false;
    this.cambio = true;

    this.raton = new THREE.Vector2();
    this.rayo = new THREE.Raycaster();
    this.renderer.domElement.addEventListener("pointermove", (e) => this.alMoverRaton(e));
    this.renderer.domElement.addEventListener("pointerleave", () => this.alInformar?.(""));

    this.tiempoAnterior = performance.now();
    this.renderer.setAnimationLoop((tiempo) => this.cuadro(tiempo));
    this.observador = new ResizeObserver(() => this.ajustarTamano());
  }

  // Pone el lienzo dentro del panel de un reto.
  montar(contenedor, alInformar) {
    contenedor.appendChild(this.renderer.domElement);
    this.contenedor = contenedor;
    this.alInformar = alInformar;
    this.observador.disconnect(); // se ajusta cada vez que el panel cambia de tamaño
    this.observador.observe(contenedor);
  }

  mirar({ objetivo, posicion }) {
    this.controles.target.set(...objetivo);
    this.camera.position.set(...posicion);
    this.controles.update();
  }

  // De noche el cielo cambia, hay menos luz y se esconden la cuadrícula y los ejes.
  ponerNoche(noche) {
    this.scene.background = noche ? this.cielos.noche : this.cielos.dia;
    this.ambiente.color.set(noche ? "#f2eeff" : "#ffffff");
    this.ambiente.groundColor.set(noche ? "#b89a94" : "#667788");
    this.ambiente.intensity = noche ? 2.1 : 2.2;
    this.sol.color.set(noche ? "#ffe6cc" : "#ffffff");
    this.sol.intensity = noche ? 1.5 : 1.4;
    this.guias.visible = !noche;
  }

  ajustarTamano() {
    if (!this.contenedor) return;
    const { clientWidth: ancho, clientHeight: alto } = this.contenedor;
    if (ancho === 0 || alto === 0) return;
    this.renderer.setSize(ancho, alto);
    this.camera.aspect = ancho / alto;
    this.camera.updateProjectionMatrix();
  }

  // Muestra un mundo ya armado, sin animación.
  mostrar(mundo) {
    this.terminarAnimacion();
    this.mundo = mundo;
    this.personaje.ubicar(mundo.personaje);
    this.cambio = true;
  }

  // Empieza desde el mundo inicial y aplica las acciones de a poco.
  animar(inicial, acciones) {
    this.mostrar(new Mundo(inicial));
    this.cola = acciones;
    this.siguiente = 0;
    this.acumulado = 0;
    if (acciones.length === 0) return Promise.resolve();
    return new Promise((resolver) => (this.alTerminar = resolver));
  }

  saltar() {
    this.aplicar(this.cola.length - this.siguiente, false);
  }

  // Aplica hasta "cuantas" acciones. Si el personaje se mueve, por defecto se
  // detiene ahí para dejarlo caminar antes de seguir.
  aplicar(cuantas, esperarAlPersonaje = true) {
    for (let i = 0; i < cuantas && this.siguiente < this.cola.length; i++) {
      const accion = this.cola[this.siguiente++];
      this.mundo.aplicar(accion);
      this.cambio = true;
      if (accion.tipo === "personaje") {
        this.personaje.caminarA(accion);
        if (esperarAlPersonaje) break;
      }
    }
    if (this.cola.length > 0 && this.siguiente >= this.cola.length) this.terminarAnimacion();
  }

  // Deja de animar y avisa a quien estaba esperando el final.
  terminarAnimacion() {
    this.cola = [];
    const avisar = this.alTerminar;
    this.alTerminar = null;
    avisar?.();
  }

  cuadro(tiempo) {
    const segundos = Math.min((tiempo - this.tiempoAnterior) / 1000, 0.1);
    this.tiempoAnterior = tiempo;
    if (this.cola.length > 0 && !this.personaje.destino) {
      this.acumulado += segundos * this.velocidad;
      const cuantas = Math.floor(this.acumulado);
      this.acumulado -= cuantas;
      this.aplicar(cuantas);
    }
    if (this.cambio) this.redibujarBloques();
    this.personaje.animar(segundos);
    this.controles.update();
    if (this.contenedor) this.renderer.render(this.scene, this.camera);
  }

  // Arma de nuevo los InstancedMesh, uno por tipo de bloque.
  redibujarBloques() {
    this.cambio = false;
    const porTipo = {};
    for (const b of this.mundo.lista()) (porTipo[b.tipo] ??= []).push(b);

    for (const tipo of Object.keys(this.capas)) {
      if (!porTipo[tipo]) this.capas[tipo].mesh.count = 0;
    }
    const matriz = new THREE.Matrix4();
    const color = new THREE.Color();
    for (const [tipo, bloques] of Object.entries(porTipo)) {
      const capa = this.capaCon(tipo, bloques.length);
      capa.bloques = bloques;
      bloques.forEach((b, i) => {
        capa.mesh.setMatrixAt(i, matriz.makeTranslation(b.x, b.y, b.z));
        const colores = VARIOS_COLORES[tipo] ?? ["#ffffff"];
        const propio = colores[(b.x * 7 + b.z * 3 + b.y) % colores.length] ?? colores[0];
        const tinte = this.colorPorHilo ? COLORES_HILO[b.hilo % COLORES_HILO.length] : propio;
        capa.mesh.setColorAt(i, color.set(tinte));
      });
      capa.mesh.count = bloques.length;
      capa.mesh.instanceMatrix.needsUpdate = true;
      capa.mesh.instanceColor.needsUpdate = true;
    }

    const luces = Object.entries(CON_LUZ).flatMap(([tipo, dy]) => (porTipo[tipo] ?? []).flatMap((b) => [b.x, b.y + dy, b.z]));
    this.brillo.visible = luces.length > 0;
    if (luces.length === this.numeroLuces) return;
    this.numeroLuces = luces.length;
    this.brillo.geometry.dispose();
    this.brillo.geometry = new THREE.BufferGeometry().setAttribute("position", new THREE.Float32BufferAttribute(luces, 3));
  }

  // Devuelve la capa de un tipo con espacio para "cantidad" bloques; si no cabe, la agranda.
  capaCon(tipo, cantidad) {
    const capa = this.capas[tipo];
    if (capa && capa.mesh.instanceMatrix.count >= cantidad) return capa;
    const capacidad = Math.max(256, 2 ** Math.ceil(Math.log2(cantidad)));
    const materiales = capa ? capa.mesh.material : materialesDe(tipo);
    const mesh = new THREE.InstancedMesh(capa?.mesh.geometry ?? geometriaDe(tipo), materiales, capacidad);
    mesh.setColorAt(0, new THREE.Color("#ffffff"));
    if (TRANSPARENTES.includes(tipo)) mesh.renderOrder = 1;
    if (capa) {
      this.scene.remove(capa.mesh);
      capa.mesh.dispose();
    }
    this.scene.add(mesh);
    this.capas[tipo] = { mesh, bloques: [] };
    return this.capas[tipo];
  }

  cambiarColorPorHilo(activo) {
    this.colorPorHilo = activo;
    this.cambio = true;
  }

  alMoverRaton(evento) {
    const caja = this.renderer.domElement.getBoundingClientRect();
    this.raton.set(((evento.clientX - caja.left) / caja.width) * 2 - 1, -((evento.clientY - caja.top) / caja.height) * 2 + 1);
    this.rayo.setFromCamera(this.raton, this.camera);
    const mallas = Object.values(this.capas).map((c) => c.mesh);
    const choque = this.rayo.intersectObjects(mallas)[0];
    if (choque) {
      const capa = Object.values(this.capas).find((c) => c.mesh === choque.object);
      const b = capa.bloques[choque.instanceId];
      const hilo = b.hilo > 0 ? `, hilo ${b.hilo}` : "";
      this.alInformar?.(`(${b.x}, ${b.y}, ${b.z}) ${b.tipo}${hilo}`);
      return;
    }
    // Si no hay bloque, muestra el punto del suelo (y = 0).
    const suelo = new THREE.Plane(new THREE.Vector3(0, 1, 0), 0.5);
    const punto = this.rayo.ray.intersectPlane(suelo, new THREE.Vector3());
    this.alInformar?.(punto ? `(${Math.round(punto.x)}, 0, ${Math.round(punto.z)}) aire` : "");
  }
}
