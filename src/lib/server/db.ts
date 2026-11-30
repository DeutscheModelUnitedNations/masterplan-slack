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
	`CREATE TABLE IF NOT EXISTS people (
		id INT AUTO_INCREMENT PRIMARY KEY,
		conference_id INT NOT NULL,
		name VARCHAR(255) NOT NULL,
		email VARCHAR(255) NULL,
		UNIQUE KEY uniq_people_conference_name (conference_id, name),
		UNIQUE KEY uniq_people_conference_email (conference_id, email),
		FOREIGN KEY (conference_id) REFERENCES conferences(id) ON DELETE CASCADE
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
	// conference_id NULL = Rolle gilt für alle Veranstaltungen.
	`CREATE TABLE IF NOT EXISTS role_assignments (
		id INT AUTO_INCREMENT PRIMARY KEY,
		email VARCHAR(255) NOT NULL,
		role_id INT NOT NULL,
		conference_id INT NULL,
		KEY idx_role_assignments_email (email),
		FOREIGN KEY (role_id) REFERENCES roles(id) ON DELETE CASCADE,
		FOREIGN KEY (conference_id) REFERENCES conferences(id) ON DELETE CASCADE
	) ENGINE=InnoDB`
];

// Startrollen, nur angelegt solange es noch gar keine Rolle gibt - danach frei editierbar.
const STARTER_ROLES: [string, string[]][] = [
	['Planung', ['schedule.edit', 'people.edit', 'groups.edit', 'locations.edit', 'data.import', 'data.export']],
	['Versand', ['schedule.read', 'people.read', 'slack.send_live']],
	['Lesen', ['schedule.read', 'people.read', 'groups.read', 'locations.read']]
];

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
