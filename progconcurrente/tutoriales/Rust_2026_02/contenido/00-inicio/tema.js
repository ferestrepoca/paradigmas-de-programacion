export default {
  titulo: "Introducción",

  teoria: [
    {
      tipo: "portada",
      titulo: "Rust en un mundo de cubos",
      logo: "logos/rust.svg",
      subtitulo: "Tutorial de programación concurrente",
      detalles: ["Lenguajes de Programación, Universidad Nacional de Colombia, 2026-2"],
      integrantes: ["Kevin, Victor, Keynes, Daniel y Jonathan"],
    },
    {
      tipo: "linea-tiempo",
      titulo: "C, C++ y Rust en el tiempo",
      desde: 1970,
      hasta: 2026,
      lenguajes: [
        {
          nombre: "C",
          color: "#8a9bb4",
          icono: "logos/c.svg",
          hitos: [
            [1972, "Dennis Ritchie lo crea en Bell Labs para escribir Unix"],
            [1989, "Primer estándar, ANSI C"],
            [2011, "C11 agrega hilos a la librería estándar"],
            [2024, "Sale C23"],
          ],
        },
        {
          nombre: "C++",
          color: "#5b8def",
          icono: "logos/cpp.svg",
          hitos: [
            [1979, "Bjarne Stroustrup empieza \"C con clases\""],
            [1985, "Primera versión pública"],
            [1998, "Primer estándar ISO"],
            [2011, "C++11 trae std::thread y un modelo de memoria para hilos"],
            [2020, "Sale C++20"],
          ],
        },
        {
          nombre: "Rust",
          color: "#e8743b",
          icono: "logos/rust.svg",
          claro: true,
          hitos: [
            [2006, "Graydon Hoare lo empieza como proyecto personal"],
            [2009, "Mozilla empieza a patrocinarlo"],
            [2015, "Rust 1.0, el 15 de mayo"],
            [2021, "Nace la Rust Foundation"],
            [2022, "Linux 6.1 acepta código en Rust"],
            [2025, "Edición 2024 y deja de ser experimental en Linux"],
            [2026, "El que más crece en GitHub, en plena ola de IA"],
          ],
        },
      ],
    },
    {
      tipo: "fotos",
      titulo: "De C a Rust en cuatro momentos",
      fotos: [
        {
          imagen: "fotos/pdp11.jpg",
          alt: "Computador PDP-11 abierto, con su panel de interruptores",
          anio: 1972,
          titulo: "C nace con Unix",
          texto: "Corría en un PDP-11 como este. El programador maneja la memoria a mano: es rápido, pero fácil equivocarse.",
        },
        {
          imagen: "fotos/ascensor.jpg",
          alt: "Ascensor fuera de servicio",
          anio: 2006,
          titulo: "Un ascensor dañado",
          texto: "El software del ascensor de Graydon Hoare se bloquea y le toca subir 21 pisos a pie. Ahí empieza Rust.",
        },
        {
          imagen: "fotos/mozilla.jpg",
          alt: "Entrada de la sede de Mozilla en Mountain View",
          anio: 2009,
          titulo: "Mozilla lo apoya",
          texto: "Los creadores de Firefox buscaban un navegador más rápido y seguro, y empiezan a patrocinarlo.",
        },
        {
          imagen: "logos/rust.svg",
          alt: "Logo de Rust",
          logo: true,
          anio: 2015,
          titulo: "Sale Rust 1.0",
          texto: "El nombre viene de la roya, un hongo muy difícil de matar. En inglés se llama <i>rust</i>.",
        },
      ],
      creditos: "Fotos de Wikimedia Commons: PDP-11, Todd Dailey (CC BY-SA 2.0); ascensor (ilustrativa), Orderinchaos (CC BY-SA 4.0); Mozilla, Fmarier (CC BY-SA 3.0), recortadas. Logo: Rust Foundation (CC BY 4.0).",
    },
    {
      tipo: "barras",
      titulo: "2026: con la IA, Rust es el que más crece",
      subtitulo: "Cuánto crecieron los colaboradores por mes en GitHub, de septiembre de 2025 a septiembre de 2026",
      barras: [
        { nombre: "Rust", valor: 162, icono: "logos/rust.svg", claro: true, destacada: true },
        { nombre: "TypeScript", valor: 134, icono: "logos/typescript.svg" },
        { nombre: "Python", valor: 118, icono: "logos/python.svg" },
        { nombre: "Java", valor: 30, icono: "logos/java.svg" },
      ],
      tarjetas: [
        {
          titulo: "¿Por qué calza con la IA?",
          texto: "La IA escribe y el compilador revisa al instante. Es nuestra lectura: GitHub no dice la causa.",
        },
        {
          titulo: "Ya hay proyectos grandes",
          texto: "Bun, que ejecuta JavaScript, pasó 535.000 líneas de Zig a Rust en 11 días con Claude. Después tocó arreglar 19 cosas que se dañaron.",
        },
        {
          titulo: "Ojo con la cifra",
          texto: "Es el que más crece en porcentaje. El más usado sigue siendo TypeScript.",
        },
      ],
      fuente: "Fuentes: GitHub, Octoverse 2026; equipo de Bun, 2026.",
    },
    {
      tipo: "cubos",
      titulo: "Anthropic pasó su API de Python a Rust",
      foto: {
        imagen: "fotos/anthropic.jpg",
        alt: "Letrero de Anthropic frente a un edificio",
        pie: "La empresa que hace Claude, con sede en San Francisco",
      },
      cifras: [
        ["70 %", "menos CPU por petición"],
        ["80 %", "menos memoria (o incluso más)"],
        ["20 %", "menos espera para empezar a responder"],
      ],
      pregunta: "¿Rust y Python daban lo mismo?",
      leyenda: ["bien", "con diferencias"],
      pasos: [
        {
          boton: "Pruebas, abril",
          porcentaje: 98,
          texto: "de las pruebas pasan en Rust. ¿Ustedes ya lo publicarían?",
        },
        {
          boton: "Uso real, abril",
          porcentaje: 24,
          texto: "de las peticiones reales le llegaba igual al modelo. A veces por un emoji que Python escribía distinto.",
        },
        {
          boton: "Mayo",
          porcentaje: 6.5,
          texto: "al aparecer más tipos de petición. Hasta un límite de 1 millón de tokens se leía como 200.000.",
        },
        {
          boton: "Agosto",
          porcentaje: 99.6,
          texto: "después de meses de arreglos. En septiembre salió al público: que compile no significa que haga lo mismo.",
        },
      ],
      fuente: "Cifras de la propia Anthropic, 25 de noviembre de 2026.",
    },
    {
      tipo: "tarjetas",
      titulo: "¿Por qué Rust?",
      entrada: "C y C++ son rápidos, pero dejan que el programador se equivoque con la memoria. Rust busca la misma velocidad sin esos errores.",
      columnas: 2,
      tarjetas: [
        {
          titulo: "Tan rápido como C y C++",
          texto: "Compila a código de máquina y no tiene recolector de basura, así que no hay pausas para limpiar memoria mientras el programa corre.",
        },
        {
          titulo: "Seguro con la memoria",
          texto: "Microsoft y el equipo de Chrome contaron que cerca del 70 % de sus fallas de seguridad graves venían de errores de memoria. En Rust la mayoría de esos errores no compilan.",
        },
        {
          titulo: "Hilos sin miedo",
          texto: "Si dos hilos pueden tocar el mismo dato sin protección, el compilador lo rechaza. El error se ve al compilar y no en producción.",
        },
        {
          titulo: "Lo quieren quienes lo usan",
          texto: "En la encuesta de Stack Overflow de 2026, el 67 % de quienes lo usan quieren seguir con él. Y cada vez son más: pasó del 14,9 % al 18 % de los encuestados.",
        },
      ],
    },
    {
      tipo: "tarjetas",
      titulo: "¿Dónde se usa hoy?",
      columnas: 3,
      tarjetas: [
        {
          titulo: "Sistemas operativos",
          icono: "logos/linux.svg",
          texto: "Linux acepta código en Rust desde la versión 6.1. Android escribe en Rust sus partes nuevas: en 2025 los errores de memoria bajaron a menos del 20 % de sus vulnerabilidades.",
        },
        {
          titulo: "La nube",
          icono: "logos/cloudflare.svg",
          texto: "AWS corre Lambda sobre Firecracker, sus máquinas virtuales livianas. Cloudflare atiende su tráfico con Pingora. Discord pasó a Rust servicios que antes tenía en Go.",
        },
        {
          titulo: "Navegadores",
          icono: "logos/firefox.svg",
          texto: "Firefox calcula los estilos CSS con Stylo, un motor en Rust que reparte el trabajo entre los núcleos del procesador.",
        },
        {
          titulo: "Herramientas para programar",
          icono: "logos/python.svg",
          texto: "uv y Ruff, para Python; el editor Zed; Deno, para JavaScript. Se volvieron populares por lo rápidas.",
        },
        {
          titulo: "Videojuegos",
          icono: "logos/bevyengine.svg",
          texto: "Bevy es un motor de juegos hecho en Rust. Al final del tutorial vemos Horizon, un juego de cubos reescrito en Rust.",
        },
        {
          titulo: "Cosas pequeñas",
          icono: "logos/wasm.svg",
          texto: "Como no necesita recolector de basura ni sistema operativo, también corre en microcontroladores y en WebAssembly dentro del navegador.",
        },
      ],
    },
    {
      tipo: "tarjetas",
      titulo: "Cómo es el lenguaje",
      columnas: 3,
      tarjetas: [
        {
          titulo: "Concurrente",
          destacada: true,
          texto: `
            <p>Es el tema de este tutorial. Rust trae hilos del sistema operativo, canales para pasar mensajes, <code>Arc</code> y <code>Mutex</code> para compartir datos, y <code>async</code> para miles de tareas a la vez.</p>
            <p>Los tipos <code>Send</code> y <code>Sync</code> le dicen al compilador qué se puede mandar o compartir entre hilos. Por eso una condición de carrera sobre datos no compila.</p>`,
        },
        {
          titulo: "Compilado",
          texto: "<code>rustc</code> traduce el programa a código de máquina antes de correrlo, con LLVM por debajo. Sale un ejecutable que no necesita intérprete ni máquina virtual.",
        },
        {
          titulo: "Tipado estático y fuerte",
          texto: "Cada valor tiene un tipo fijo que se revisa al compilar. Casi nunca hay que escribirlo, porque el compilador lo deduce.",
        },
        {
          titulo: "Multiparadigma",
          texto: "Imperativo, funcional (closures, iteradores) y genérico con traits. Tiene métodos, pero no herencia.",
        },
        {
          titulo: "Sin recolector de basura",
          texto: "Cada valor tiene un dueño y se libera cuando el dueño sale de su bloque. Nadie puede usar memoria ya liberada.",
        },
        {
          titulo: "Abstracciones sin costo",
          texto: "Iteradores, genéricos y closures quedan tan rápidos como el ciclo escrito a mano.",
        },
        {
          titulo: "Expresivo",
          texto: "Enums con datos, <code>match</code> que obliga a cubrir todos los casos y errores con <code>Result</code> en vez de excepciones.",
        },
      ],
    },
  ],
};
