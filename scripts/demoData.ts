// Erfundene Demo-Daten (keine echten Personen): für bun run db:seed:demo, den Fake-Slack und die
// Browser-Tests. Nachnamen sind Bäume, E-Mails enden auf @example.invalid.

export const DEMO_YEAR = 2089;

const NAMES = [
	'Alma Ahorn',
	'Bruno Birke',
	'Emil Eiche',
	'Erik Erle',
	'Ella Esche',
	'Finn Fichte',
	'Hanna Hasel',
	'Kai Kiefer',
	'Lena Lärche',
	'Luca Linde',
	'Paul Pappel',
	'Pia Platane',
	'Uwe Ulme',
	'Wanda Weide',
	'Zoe Zeder',
	'Bea Buche',
	'Eva Eibe',
	'Hugo Holunder',
	'Kim Kastanie',
	'Wim Wacholder'
];

const ascii = (s: string) =>
	s.toLowerCase().replace(/ä/g, 'ae').replace(/ö/g, 'oe').replace(/ü/g, 'ue').replace(/ß/g, 'ss');

export const DEMO_PEOPLE = NAMES.map((name) => ({
	name,
	email: `${ascii(name).replace(' ', '.')}@example.invalid`
}));

// So steht jede Person im Fake-Slack: die meisten mit derselben E-Mail (sicherer Treffer), eine nur
// mit ähnlichem Namen (unsicher, könnte jemand anderes sein), die letzten zwei gar nicht.
export const FAKE_SLACK_USERS = DEMO_PEOPLE.slice(0, -2).map((p, i) => ({
	id: `UDEMO${String(i + 1).padStart(3, '0')}`,
	real_name: p.name === 'Kai Kiefer' ? 'Kalle Kiefer' : p.name,
	email: p.name === 'Kai Kiefer' ? null : p.email
}));
