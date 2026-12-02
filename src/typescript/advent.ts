export async function readInput(year: int, day: int): Promise<string> {
  const f = Bun.file(`resources/${year}/day${day}.txt`);
  return f.text();
}
