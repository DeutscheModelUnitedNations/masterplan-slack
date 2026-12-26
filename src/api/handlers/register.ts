import './event';
import './schedule';
import './places';
import './roles';
import './slack';
import './plan';
import './shuttles';
import './drinks';
import './ai';
import './trash';

import { building, dev } from '$app/env';
import { clientCreator } from '#api/rumble.ts';

// Im Dev-Server und beim Build den typisierten Client neu schreiben (wie im Delegator).
if (dev || building) {
	await clientCreator({
		outputPath: 'src/lib/api/rumbleClient',
		apiUrl: '/api/graphql',
		useExternalUrqlClient: '../client',
		removeExisting: false
	});
}
