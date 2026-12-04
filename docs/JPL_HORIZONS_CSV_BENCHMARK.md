# Come esportare dati JPL Horizons per il benchmark Astrometry

## Aggiornare AstDyn (submodule)

Il codice AstDyn è in **external/ITALOccultLibrary** (repo [ITALOccult/AstDyn](https://github.com/ITALOccult/AstDyn)). Per riscaricare/aggiornare al branch **main**:

```bash
cd /Users/michelebigi/Documents/Develop/ASTDYN/IOccultCalc
git submodule update --init --remote external/ITALOccultLibrary
```

Se hai modifiche locali nel submodule e vuoi scartarle e allinearti a `main`:

```bash
cd external/ITALOccultLibrary
git fetch origin
git checkout main
git reset --hard origin/main
cd ../..
git add external/ITALOccultLibrary
```

---

## Dove sta il codice e come compilare

- **Codice benchmark**: `external/ITALOccultLibrary/astdyn/` (sottocartella del repo IOccultCalc).
- **Per non avere "directory inesistente"**: i comandi sotto vanno eseguiti dalla **root del progetto IOccultCalc**, non da dentro `astdyn`.

**Compilare dalla root IOccultCalc:**
```bash
cd /Users/michelebigi/Documents/Develop/ASTDYN/IOccultCalc
cmake -B build -DASTDYN_BUILD_BENCHMARKS=ON
cmake --build build --target compare_jpl_horizons_astrometry
```

**Se compili da dentro `astdyn`** (es. `cd external/ITALOccultLibrary/astdyn` oppure repo standalone):
- Prima **cancella la cartella build** altrimenti CMake riusa la cache e il target benchmark non compare:
```bash
cd /path/to/astdyn
rm -rf build
cmake -B build -DASTDYN_BUILD_BENCHMARKS=ON
cmake --build build --target compare_jpl_horizons_astrometry
```
- L’eseguibile sarà in `build/benchmarks/compare_jpl_horizons_astrometry`.

**Esempio di esecuzione (da dentro `astdyn`, con DE441 part 2):**
```bash
./build/benchmarks/compare_jpl_horizons_astrometry benchmarks/sample_jpl_horizons_9col.csv report.csv $HOME/.ioccultcalc/ephemerides/de441_part-2.bsp
```
(Path completo esempio: `/Users/michelebigi/.ioccultcalc/ephemerides/de441_part-2.bsp`.)

In uscita vedrai **Vector frame: ecliptic** (default: i vettori nel CSV sono trattati come eclittica J2000). Se i vettori JPL sono in equatoriale ICRF e hai uno scarto ~18°, rilancia con il 5° argomento `equatorial`:
```bash
./build/benchmarks/compare_jpl_horizons_astrometry ... de441_part-2.bsp equatorial
```

**Eseguire il benchmark:**
```bash
./build/external/ITALOccultLibrary/astdyn/benchmarks/compare_jpl_horizons_astrometry \
  external/ITALOccultLibrary/astdyn/benchmarks/sample_jpl_horizons_9col.csv \
  benchmark_report.csv \
  $HOME/.ioccultcalc/ephemerides/de441.bsp
```
(Oppure sostituisci il path del CSV e quello di `de441.bsp` con i tuoi.)

---

Il benchmark `compare_jpl_horizons_astrometry` (e `compare_jpl_horizons`) richiede un CSV con colonne:

```text
Epoch_MJD,X_AU,Y_AU,Z_AU,VX_AUD,VY_AUD,VZ_AUD,RA_deg,Dec_deg
```

- **Posizione/velocità**: eliocentriche, **eclittica J2000**, in **AU** e **AU/giorno**.
- **RA/Dec**: **geocentriche**, ICRF (equatoriale J2000), in **gradi decimali**.
- **Epoch_MJD**: Modified Julian Date (MJD = JD − 2400000.5).

Horizons non fornisce in una sola tabella sia i vettori che RA/Dec nello stesso riferimento; servono **due richieste** e poi si uniscono i risultati per epoca (JD/MJD).

---

## 1. Prima richiesta: tabella vettori (posizione e velocità)

1. Vai su **https://ssd.jpl.nasa.gov/horizons/**.
2. **Target Body**: inserisci il numero dell’asteroide (es. `79450`) o il nome.
3. **Observer**: lascia o seleziona **`@0`** (Solar System Barycenter) o **`Sun`** (il centro è il Sole per i vettori).
4. Clicca **Edit** sotto “Table Settings” (o nella sezione della tabella).
5. Imposta:
   - **Ephemeris Type**: **Vector Table**.
   - **Target Center**: **Sun** (coordinate eliocentriche dell’asteroide).
   - **Reference frame**: **Ecliptic and Mean Equinox of Reference Epoch** → **J2000** (eclittica J2000).
   - **Output units**: **AU and AU/day** (distanze in AU, velocità in AU/day).
   - **Output format**: **3. CSV format** (o “Comma-separated”) se disponibile; altrimenti “Standard”.
   - **Label**: spunta **Yes** per la riga di intestazione.
6. **Time span**: scegli Start time, Stop time e Step (es. step 1 day per più epoche).
7. **Generate Ephemeris**.

Salva l’output (es. `horizons_vectors.txt`). Dovresti avere colonne tipo: **JD** (o Calendar), **X**, **Y**, **Z**, **VX**, **VY**, **VZ** (in AU e AU/day, eclittica J2000).

---

## 2. Seconda richiesta: RA e Dec (geocentriche)

1. Stessa pagina Horizons, **nuova richiesta** (o cambia solo il tipo di output).
2. **Target Body**: stesso (es. `79450`).
3. **Observer**: **Geocentric** (`@399` o “Earth”).
4. Nella sezione tabella:
   - **Ephemeris Type**: **Observations** (o “Apparent RA & Dec” / “Astrometric RA & Dec”, a seconda dell’interfaccia).
   - **Reference frame**: **ICRF** o **J2000.0** (equatoriale).
   - **Units**: **Degrees** per RA e Dec (gradi decimali: RA 0–360, Dec ±90).
   - **Time span**: stesse date e step della richiesta 1.
5. **Generate Ephemeris**.

Salva (es. `horizons_radec.txt`). Dovresti avere **JD** (o data) e **RA**, **Dec** in gradi decimali.

---

## 3. Costruire il CSV finale

Per ogni epoca (stesso JD nelle due tabelle):

- **Epoch_MJD** = JD − 2400000.5  
  (es. JD 2461236.5 → MJD 61236.0).
- **X_AU, Y_AU, Z_AU, VX_AUD, VY_AUD, VZ_AUD**: dalla tabella vettori (eclittica J2000, AU, AU/day).
- **RA_deg, Dec_deg**: dalla tabella osservazioni (geocentriche, ICRF, gradi decimali).

Riga di intestazione (esattamente come nel benchmark):

```csv
Epoch_MJD,X_AU,Y_AU,Z_AU,VX_AUD,VY_AUD,VZ_AUD,RA_deg,Dec_deg
```

Esempio di riga (numeri fittizi):

```csv
61236.0,0.123456,-0.987654,-0.045678,0.001234,-0.000987,-0.000045,41.9337917,14.3172778
```

- Niente righe vuote tra intestazione e dati.
- Niente commenti `#` nelle righe che contengono dati (il parser può saltare linee che iniziano con `#`).
- Separatore: virgola.

---

## 4. Riepilogo impostazioni Horizons

| Campo / scelta        | Valore per il benchmark                          |
|----------------------|---------------------------------------------------|
| **Vettori**          | Vector Table, Center = Sun, Ecliptic J2000       |
| **Unità vettori**    | AU, AU/day                                        |
| **RA/Dec**           | Observations (o Astrometric RA & Dec), Geocentric|
| **Frame RA/Dec**     | ICRF / J2000.0                                    |
| **Unità angoli**     | Gradi decimali (RA 0–360, Dec ±90)               |
| **Epoca in CSV**     | MJD = JD − 2400000.5                              |

Dopo aver creato il CSV (es. `jpl_79450_real.csv`), puoi lanciare il benchmark con i path corretti e il file DE441 come descritto nella documentazione del benchmark.

---

## 5. Diagnosi del bias di 18°

Uno **scarto costante di ~18°** tra RA/Dec del benchmark e riferimento JPL è la “firma” di un **errore di frame di riferimento** o di **origine del vettore direzione**.

### Ipotesi A (la più probabile): Eclittica vs Equatoriale

- **Problema:** Si confrontano coordinate in **eclittica** (es. JPL) con coordinate in **equatoriale** (AstDyn/API).
- L’obliquità dell’eclittica è ~23,4°; a seconda della posizione dell’asteroide, la proiezione può dare uno scarto dell’ordine di **~18°**.
- **Verifica:** In Horizons, per la tabella RA/Dec usare **sempre** reference frame **ICRF** o **J2000.0 (equatoriale)**. Nel CSV le colonne `RA_deg`, `Dec_deg` devono essere **equatoriali geocentriche**, non eclittiche.
- **Nel codice:** I benchmark convertono pos/vel (eclittica) in equatoriale dove serve; RA/Dec in uscita sono in GCRF (equatoriale). Il confronto va fatto **solo** tra RA/Dec entrambi equatoriale.

### Ipotesi B: Direzione dal Sole invece che dalla Terra

- **Problema:** RA/Dec sono calcolate sul vettore **asteroide − Sole** (eliocentrico) invece che **asteroide − Terra** (geocentrico). L’errore è proprio di questo ordine di grandezza (~18°).
- **Verifica:** Nel benchmark e nell’API astrometry la direzione usata per RA/Dec deve essere **geocentrica**:  
  **ρ = posizione_asteroide(t − τ) − posizione_Terra(t)**  
  con τ = light-time (Terra a *t*, asteroide a *t − τ*).
- **Nel codice:**  
  - `compare_jpl_horizons`: `rho = state_at_t_tau.position - earth_pos` (Terra da DE441/PlanetaryEphemeris).  
  - API Astrometry: `raw_rho = ast_pos - earth_pos` (Terra eliocentrica e asteroide eliocentrico nello stesso frame; la differenza è il vettore geocentrico).  

Se in qualche path si usa la posizione dell’asteroide senza sottrarre la Terra, si reintroduce il bias.

### Checklist anti-bias

| Controllo | Dove |
|-----------|------|
| RA/Dec JPL nel CSV in **equatoriale** (ICRF/J2000), non eclittica | Export Horizons, colonne riferimento |
| Direzione per RA/Dec = **asteroide − Terra** (geocentrico), non − Sole | `compare_jpl_horizons`, API Astrometry |
| Terra all’istante *t*, asteroide all’istante *t − τ* (light-time) | Stessi file |
| Terra e asteroide nello **stesso frame** (GCRF/ICRF) prima della sottrazione | API: `earth_pos` e `ast_pos` entrambi da DE441/engine in GCRF [m] |

### Debug e verifica DE441

- **Benchmark** (`compare_jpl_horizons_astrometry`): all’avvio verifica che il vettore Terra (eliocentrico da DE441) non sia ~0; in tal caso stampa *"DE441 non caricato correttamente: osservatore bloccato nel Sole"* ed esce.
- Per **epoca 61131.0** e modello **Full_RKF78** il benchmark stampa su console i vettori grezzi (posizione asteroide, Terra, relativo [AU]) e RA/Dec calcolato, tutti nello stesso frame GCRF.
- **API** (`compute_observation`): se il vettore Terra (eliocentrico) ha norma &lt; 1 km, restituisce `EphemerisUnavailable` e stampa lo stesso messaggio critico.
