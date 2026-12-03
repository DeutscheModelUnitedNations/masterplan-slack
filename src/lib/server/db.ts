import mysql from 'mysql2/promise';
import type { RowDataPacket } from 'mysql2';
import { env } from '$env/dynamic/private';

// DATABASE_URL (mysql://user:pass@host:port/db) gewinnt, falls gesetzt -
// sonst einzelne DB_*-Variablen (z.B. fuer docker-compose.yaml).
const pool = env.DATABASE_URL
	? mysql.createPool(env.DATABASE_URL)
	: mysql.createPool({
			host: env.DB_HOST || 'localhost',
			port: Number(env.DB_PORT || 3306),
			user: env.DB_USER || 'masterplan',
			password: env.DB_PASSWORD || '',
			database: env.DB_NAME || 'masterplan',
			waitForConnections: true,
			connectionLimit: 10
		});

// Schema wird beim ersten Zugriff einmalig sichergestellt - kein separates
// Migrations-Tool noetig fuer eine Handvoll Tabellen.
let schemaReady: Promise<void> | null = null;

const SCHEMA_STATEMENTS = [
	// Alles (Personen, Tage, Locations, Gruppen) haengt an einer Konferenz -
	// ein neues Jahr/Event faengt einfach mit einer neuen Konferenz bei null an,
	// alte Konferenzen bleiben zum Nachschauen erhalten.
	`CREATE TABLE IF NOT EXISTS conferences (
		id INT AUTO_INCREMENT PRIMARY KEY,
		name VARCHAR(255) NOT NULL
	) ENGINE=InnoDB`,
	// Personen gehören nicht zu einer Veranstaltung, sondern zu einem Pool aus Marke und
	// Jahrgang (z.B. "munbw-2027"), den sich VBT, Konferenz usw. teilen - siehe POOL_OF_CONFERENCE.
	`CREATE TABLE IF NOT EXISTS people (
		id INT AUTO_INCREMENT PRIMARY KEY,
		pool VARCHAR(32) NOT NULL,
		name VARCHAR(255) NOT NULL,
		email VARCHAR(255) NULL,
		UNIQUE KEY uniq_people_pool_name (pool, name),
		UNIQUE KEY uniq_people_pool_email (pool, email)
	) ENGINE=InnoDB`,
	`CREATE TABLE IF NOT EXISTS schedule_days (
		id INT AUTO_INCREMENT PRIMARY KEY,
		conference_id INT NOT NULL,
		label VARCHAR(255) NOT NULL,
		date DATE NULL,
		sort_order INT NOT NULL DEFAULT 0,
		FOREIGN KEY (conference_id) REFERENCES conferences(id) ON DELETE CASCADE
	) ENGINE=InnoDB`,
	`CREATE TABLE IF NOT EXISTS locations (
		id INT AUTO_INCREMENT PRIMARY KEY,
		conference_id INT NOT NULL,
		name VARCHAR(255) NOT NULL,
		lat DOUBLE NULL,
		lng DOUBLE NULL,
		FOREIGN KEY (conference_id) REFERENCES conferences(id) ON DELETE CASCADE
	) ENGINE=InnoDB`,
	`CREATE TABLE IF NOT EXISTS schedule_items (
		id INT AUTO_INCREMENT PRIMARY KEY,
		day_id INT NOT NULL,
		time VARCHAR(32) NOT NULL DEFAULT '',
		end_time VARCHAR(32) NULL,
		title TEXT NOT NULL,
		location_id INT NULL,
		team_info BOOLEAN NOT NULL DEFAULT FALSE,
		sort_order INT NOT NULL DEFAULT 0,
		FOREIGN KEY (day_id) REFERENCES schedule_days(id) ON DELETE CASCADE,
		FOREIGN KEY (location_id) REFERENCES locations(id) ON DELETE SET NULL
	) ENGINE=InnoDB`,
	`CREATE TABLE IF NOT EXISTS schedule_assignments (
		item_id INT NOT NULL,
		person_id INT NOT NULL,
		PRIMARY KEY (item_id, person_id),
		FOREIGN KEY (item_id) REFERENCES schedule_items(id) ON DELETE CASCADE,
		FOREIGN KEY (person_id) REFERENCES people(id) ON DELETE CASCADE
	) ENGINE=InnoDB`,
	// heisst absichtlich nicht "groups" - das ist seit MySQL 8 ein reserviertes Wort
	`CREATE TABLE IF NOT EXISTS person_groups (
		id INT AUTO_INCREMENT PRIMARY KEY,
		conference_id INT NOT NULL,
		name VARCHAR(255) NOT NULL,
		UNIQUE KEY uniq_group_conference_name (conference_id, name),
		FOREIGN KEY (conference_id) REFERENCES conferences(id) ON DELETE CASCADE
	) ENGINE=InnoDB`,
	`CREATE TABLE IF NOT EXISTS person_group_members (
		group_id INT NOT NULL,
		person_id INT NOT NULL,
		PRIMARY KEY (group_id, person_id),
		FOREIGN KEY (group_id) REFERENCES person_groups(id) ON DELETE CASCADE,
		FOREIGN KEY (person_id) REFERENCES people(id) ON DELETE CASCADE
	) ENGINE=InnoDB`,
	// Rollen = Bündel von Berechtigungen (siehe src/lib/permissions.ts), als JSON-Liste.
	// Der Global Admin steht nicht hier, sondern kommt aus ADMIN_EMAILS.
	`CREATE TABLE IF NOT EXISTS roles (
		id INT AUTO_INCREMENT PRIMARY KEY,
		name VARCHAR(255) NOT NULL,
		permissions TEXT NOT NULL,
		UNIQUE KEY uniq_role_name (name)
	) ENGINE=InnoDB`,
	// pool = Marke + Jahrgang wie bei people (alle Veranstaltungen davon), NULL = alle Veranstaltungen.
	`CREATE TABLE IF NOT EXISTS role_assignments (
		id INT AUTO_INCREMENT PRIMARY KEY,
		email VARCHAR(255) NOT NULL,
		role_id INT NOT NULL,
		pool VARCHAR(32) NULL,
		KEY idx_role_assignments_email (email),
		FOREIGN KEY (role_id) REFERENCES roles(id) ON DELETE CASCADE
	) ENGINE=InnoDB`
];

// Startrollen, nur angelegt solange es noch gar keine Rolle gibt - danach frei editierbar.
const STARTER_ROLES: [string, string[]][] = [
	['Planung', ['schedule.edit', 'people.edit', 'groups.edit', 'locations.edit', 'data.import', 'data.export']],
	['Versand', ['schedule.read', 'people.read', 'slack.send_live']],
	['Lesen', ['schedule.read', 'people.read', 'groups.read', 'locations.read']]
];

// Pool einer Veranstaltung: Marke + Jahrgang, ohne beides ein eigener Pool pro Veranstaltung.
// Als SQL-Ausdruck über einen Alias "c" auf conferences.
const poolExpr = (c: string) =>
	`IF(${c}.brand IS NOT NULL AND ${c}.year IS NOT NULL, CONCAT(${c}.brand, '-', ${c}.year), CONCAT('c', ${c}.id))`;
export const POOL_EXPR = poolExpr('c');

// Reichweite von Gruppen/Orten (Spalte scope): 'event' nur die eigene Veranstaltung, 'year' alle
// des Pools (Marke + Jahrgang), 'conference' alle Jahrgänge der Konferenz (= Marke, z.B. MUNBW). Ohne Marke bleibt es bei 'event'.
// Bedingung: ist Zeile r (Besitzer-Veranstaltung owner) in Veranstaltung viewer sichtbar?
export function scopeMatch(r: string, owner: string, viewer: string): string {
	return `(${viewer}.id = ${owner}.id
		OR (${r}.scope = 'year' AND ${poolExpr(viewer)} = ${poolExpr(owner)})
		OR (${r}.scope = 'conference' AND ${owner}.brand IS NOT NULL AND ${viewer}.brand = ${owner}.brand))`;
}
export const POOL_OF_CONFERENCE = `SELECT ${POOL_EXPR} FROM conferences c WHERE c.id = ?`;

type Executor = Pick<mysql.Pool, 'execute' | 'query'>;

// Einteilungen und Gruppen von source auf target umhängen, source löschen, E-Mail übernehmen,
// falls target keine hat. Ohne eigene Transaktion - das macht der Aufrufer.
export async function movePerson(q: Executor, sourceId: number, targetId: number): Promise<void> {
	const [rows] = await q.query<RowDataPacket[]>('SELECT id, email FROM people WHERE id IN (?, ?)', [sourceId, targetId]);
	const source = rows.find((r) => r.id === sourceId);
	const target = rows.find((r) => r.id === targetId);
	await q.execute(
		'INSERT IGNORE INTO schedule_assignments (item_id, person_id) SELECT item_id, ? FROM schedule_assignments WHERE person_id = ?',
		[targetId, sourceId]
	);
	await q.execute(
		'INSERT IGNORE INTO person_group_members (group_id, person_id) SELECT group_id, ? FROM person_group_members WHERE person_id = ?',
		[targetId, sourceId]
	);
	// Erst löschen, dann die E-Mail übernehmen - sonst kollidiert sie mit dem Unique-Key.
	await q.execute('DELETE FROM people WHERE id = ?', [sourceId]);
	if (!target?.email && source?.email) {
		await q.execute('UPDATE people SET email = ? WHERE id = ?', [source.email, targetId]);
	}
}

// Altbestand: people.conference_id -> people.pool. Gleichnamige Personen eines Pools werden
// zusammengeführt (die älteste bleibt), doppelte E-Mails bei den übrigen geleert.
async function migratePeopleToPools(): Promise<void> {
	const [cols] = await pool.query<RowDataPacket[]>(
		`SELECT COUNT(*) AS cnt FROM information_schema.columns
		 WHERE table_schema = DATABASE() AND table_name = 'people' AND column_name = 'conference_id'`
	);
	if (cols[0].cnt === 0) return;
	const conn = await pool.getConnection();
	try {
		await addColumnIfMissing('people', 'pool', 'pool VARCHAR(32) NULL AFTER id'); // idempotent, falls ein Lauf abbrach
		await conn.query(`UPDATE people p JOIN conferences c ON c.id = p.conference_id SET p.pool = ${POOL_EXPR}`);
		const [dups] = await conn.query<RowDataPacket[]>(
			`SELECT p.id, k.keep FROM people p
			 JOIN (SELECT pool, name, MIN(id) AS keep FROM people GROUP BY pool, name HAVING COUNT(*) > 1) k
			   ON k.pool = p.pool AND k.name = p.name AND p.id <> k.keep`
		);
		for (const d of dups) await movePerson(conn, d.id, d.keep);
		await conn.query(
			`UPDATE people p JOIN (SELECT pool, email, MIN(id) AS keep FROM people WHERE email IS NOT NULL
			   GROUP BY pool, email HAVING COUNT(*) > 1) k
			   ON k.pool = p.pool AND k.email = p.email AND p.id <> k.keep
			 SET p.email = NULL`
		);
		const [fks] = await conn.query<RowDataPacket[]>(
			`SELECT constraint_name AS n FROM information_schema.key_column_usage
			 WHERE table_schema = DATABASE() AND table_name = 'people' AND column_name = 'conference_id'
			   AND referenced_table_name IS NOT NULL`
		);
		for (const fk of fks) await conn.query(`ALTER TABLE people DROP FOREIGN KEY \`${fk.n}\``);
		await conn.query(
			`ALTER TABLE people MODIFY pool VARCHAR(32) NOT NULL,
			   DROP INDEX uniq_people_conference_name, DROP INDEX uniq_people_conference_email,
			   DROP COLUMN conference_id,
			   ADD UNIQUE KEY uniq_people_pool_name (pool, name), ADD UNIQUE KEY uniq_people_pool_email (pool, email)`
		);
	} finally {
		conn.release();
	}
}

// Altbestand: role_assignments.conference_id -> pool der Veranstaltung.
async function migrateAssignmentsToPools(): Promise<void> {
	const [fks] = await pool.query<RowDataPacket[]>(
		`SELECT constraint_name AS n FROM information_schema.key_column_usage
		 WHERE table_schema = DATABASE() AND table_name = 'role_assignments' AND column_name = 'conference_id'
		   AND referenced_table_name IS NOT NULL`
	);
	const [cols] = await pool.query<RowDataPacket[]>(
		`SELECT COUNT(*) AS cnt FROM information_schema.columns
		 WHERE table_schema = DATABASE() AND table_name = 'role_assignments' AND column_name = 'conference_id'`
	);
	if (cols[0].cnt === 0) return;
	await addColumnIfMissing('role_assignments', 'pool', 'pool VARCHAR(32) NULL AFTER role_id');
	await pool.query(`UPDATE role_assignments a JOIN conferences c ON c.id = a.conference_id SET a.pool = ${POOL_EXPR}`);
	for (const fk of fks) await pool.query(`ALTER TABLE role_assignments DROP FOREIGN KEY \`${fk.n}\``);
	await pool.query('ALTER TABLE role_assignments DROP COLUMN conference_id');
}

// MySQL kennt kein "ADD COLUMN IF NOT EXISTS" (anders als MariaDB) - daher
// vor dem ALTER erst per information_schema pruefen, ob die Spalte schon da ist.
async function addColumnIfMissing(table: string, column: string, definition: string): Promise<void> {
	const [rows] = await pool.query<RowDataPacket[]>(
		`SELECT COUNT(*) AS cnt FROM information_schema.columns
		 WHERE table_schema = DATABASE() AND table_name = ? AND column_name = ?`,
		[table, column]
	);
	if (rows[0].cnt > 0) return;
	await pool.query(`ALTER TABLE ${table} ADD COLUMN ${definition}`);
}

// Spalte auf TEXT umstellen, falls sie noch ein kürzerer Typ ist (nur einmal nötig).
async function widenToTextIfNeeded(table: string, column: string): Promise<void> {
	const [rows] = await pool.query<RowDataPacket[]>(
		`SELECT data_type AS t FROM information_schema.columns
		 WHERE table_schema = DATABASE() AND table_name = ? AND column_name = ?`,
		[table, column]
	);
	if (rows[0]?.t === 'varchar') await pool.query(`ALTER TABLE ${table} MODIFY ${column} TEXT NOT NULL`);
}

async function ensureSchema(): Promise<void> {
	if (!schemaReady) {
		schemaReady = (async () => {
			for (const statement of SCHEMA_STATEMENTS) {
				await pool.query(statement);
			}
			// end_time kam nachtraeglich dazu - bei bereits existierender Tabelle nachziehen.
			await addColumnIfMissing('schedule_items', 'end_time', 'end_time VARCHAR(32) NULL AFTER time');
			// date ebenso - optional, fuer "Heute"-Markierung und Jetzt-Linie im Kalender.
			await addColumnIfMissing('schedule_days', 'date', 'date DATE NULL AFTER label');
			// Marke (Akzentfarbe/Logo/Slack-Workspace), Veranstaltungsart und Jahrgang.
			await addColumnIfMissing('conferences', 'brand', 'brand VARCHAR(16) NULL AFTER name');
			await addColumnIfMissing('conferences', 'kind', 'kind VARCHAR(16) NULL AFTER brand');
			await addColumnIfMissing('conferences', 'year', 'year SMALLINT NULL AFTER kind');
			// Programmpunkte aus alten Masterplänen sind teils länger als 255 Zeichen.
			await widenToTextIfNeeded('schedule_items', 'title');
			await migratePeopleToPools();
			await migrateAssignmentsToPools();
			await addColumnIfMissing('person_groups', 'scope', "scope VARCHAR(16) NOT NULL DEFAULT 'event' AFTER name");
			await addColumnIfMissing('locations', 'scope', "scope VARCHAR(16) NOT NULL DEFAULT 'event' AFTER name");
			const [roleCount] = await pool.query<RowDataPacket[]>('SELECT COUNT(*) AS cnt FROM roles');
			if (roleCount[0].cnt === 0) {
				for (const [name, permissions] of STARTER_ROLES) {
					await pool.execute('INSERT INTO roles (name, permissions) VALUES (?, ?)', [name, JSON.stringify(permissions)]);
				}
			}
		})();
	}
	return schemaReady;
}

export async function db() {
	await ensureSchema();
	return pool;
}
