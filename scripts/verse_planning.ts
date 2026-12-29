// Draait voor elke render (project: pre-render in _quarto.yml).
// quarto preview bewaart de tabel van de studieplanner en merkt niet dat het
// Excel-bestand is veranderd. Zonder die bewaarde versie leest hij het opnieuw in.
try {
  Deno.removeSync(".quarto/_freeze/planning", { recursive: true });
} catch {
  // er was nog niets bewaard
}
