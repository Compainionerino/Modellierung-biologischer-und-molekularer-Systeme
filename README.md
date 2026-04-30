# MolGenMod

Kurze Anleitung zum Generieren der Simulationsergebnisse.

## Parameter auswaehlen

Die Parameter werden in `simulation_config.R` gesetzt. Dort können unter anderem
die Repressilator-Parameter, Toggle-Switch-Parameter, Kopplungsparameter und
Anfangswerte angepasst werden.

Wichtig ist insbesondere:

```r
coupling_direction <- "bidirectional"
```

Mögliche Werte sind:

- `"oscillator_to_switch"`
- `"switch_to_oscillator"`
- `"bidirectional"`

Die Stärke der bidirektionalen Kopplung wird über `A1`, `B1`, `A2` und `B2`
in `coupling_parameters` gewählt.

## Simulation starten

Die Simulation wird über `run_simulation.R` gestartet. In RStudio kann dazu
ausgeführt werden:

```r
source("run_simulation.R")
```

Das Skript liest die Werte aus `simulation_config.R`, simuliert das gekoppelte
System und erzeugt die zugehörigen Plots.

## Outputs

Neue Simulationsergebnisse werden im Ordner `Figures` gespeichert.

Bereits zuvor erzeugte oder fuer die Ausarbeitung verwendete Abbildungen liegen
im Ordner `Bilder`
