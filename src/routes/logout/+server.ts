import { signOut } from '#api/services/auth.ts';

export const GET = (event) => signOut(event);
