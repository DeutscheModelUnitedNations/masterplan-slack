import { signOut } from '$api/services/auth';

export const GET = (event) => signOut(event);
