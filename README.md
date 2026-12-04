# ITALOccultCalc — ARCHIVIATO

> 🗄️ **Questo repository è ARCHIVIATO e non viene più mantenuto.**
>
> Il motore e il tool aggiornati (settembre–ottobre 2026) vivono in
> **[ITALOccult/AstDyn](https://github.com/ITALOccult/AstDyn)** (tag **`v1.2.0`**):
> il repository AstDyn contiene sia la libreria `astdyn` sia il motore CLI
> `ioccultcalc`.
>
> Questo repository aggancia AstDyn come submodule in
> [`external/ITALOccultLibrary`](external/ITALOccultLibrary), puntato alla versione
> unica **`v1.2.0`** (commit `0ff5e6b`).

## Stato del link tra i due repository

| Repository | Ruolo | Versione |
|------------|-------|----------|
| [ITALOccult/AstDyn](https://github.com/ITALOccult/AstDyn) | motore + tool (canonico) | `v1.2.0` (`0ff5e6b`) |
| ITALOccult/ITALOccultCalc | tool storico (screening/geometria) | `main` → submodule AstDyn `v1.2.0` |

Per clonare con il submodule già allineato:

```bash
git clone --recurse-submodules git@github.com:ITALOccult/ITALOccultCalc.git
```

## Documentazione

La documentazione storica del progetto è in [`docs/`](docs/).
Il manuale e il paper scientifico aggiornati sono nel repository AstDyn.
