// „1 Tag“, „3 Tage“
export const count = (n: number, one: string, many: string) => `${n} ${n === 1 ? one : many}`;
