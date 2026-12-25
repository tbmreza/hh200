import { sveltekit } from '@sveltejs/kit/vite';
import { defineConfig } from 'vite';

export default defineConfig({
  plugins: [sveltekit()],

  // Development mode HMR.
  server: {
    proxy: {
      // hh200 refuses requests whose Origin isn't their Host, so keep the Host.
      '/api': { target: 'http://localhost:8089', changeOrigin: false }
    }
  }
});
