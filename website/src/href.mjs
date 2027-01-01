/** The address of a page or of a file in `public/`, below the base path of the site. */
export const href = (path = '') => `${import.meta.env.BASE_URL.replace(/\/$/, '')}/${path}`;
