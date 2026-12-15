// Serves the static game in ./dist. Everything lives under /reversi/ so the
// same build works at pixelicious.com/reversi/ and on workers.dev.
export default {
  async fetch(request, env) {
    const url = new URL(request.url);
    if (url.pathname === '/') {
      return Response.redirect(url.origin + '/reversi/', 302);
    }
    return env.ASSETS.fetch(request);
  },
};
