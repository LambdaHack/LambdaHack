/* What SDL's Direct3D 9 renderer, its default on Windows, does to a game when
 * the window changes size or the device is lost, imitated on any renderer:
 * the textures drawn into are emptied and SDL_RENDER_TARGETS_RESET is sent.
 * And what the move of a fullscreen window to another monitor does to its
 * size. Built and preloaded into the game by `make testLostPicture`.
 *
 * LOSE     the number of the SDL_RenderPresent after which that happens,
 *          or 0 for each of them
 * EXPOSE   the number of the one after which the window reports being exposed,
 *          on which the game redraws the screen
 * MOVE     the number of the one after which the window gets the size
 *          of a monitor of 1024x768
 * PICTURE  the file that gets the pixels of each picture about to be shown,
 *          so that the last one stays
 */
#define _GNU_SOURCE
#include <SDL.h>
#include <dlfcn.h>
#include <stdio.h>
#include <stdlib.h>

#define REAL(name) ((__typeof__(&name))dlsym(RTLD_NEXT, #name))
#define TARGETS 64

static SDL_Texture *targets[TARGETS];
static int presents = 0;

static void die(const char *what) {
  fprintf(stderr, "lost-picture: %s: %s\n", what, SDL_GetError());
  exit(1);
}

static int is_at(const char *variable) {
  const char *at = getenv(variable);
  return at && (atoi(at) == 0 || atoi(at) == presents);
}

SDL_Texture *SDL_CreateTexture(SDL_Renderer *renderer, Uint32 format,
                               int access, int w, int h) {
  SDL_Texture *texture =
      REAL(SDL_CreateTexture)(renderer, format, access, w, h);
  if (texture && access == SDL_TEXTUREACCESS_TARGET) {
    int i = 0;
    while (i < TARGETS && targets[i]) i++;
    if (i == TARGETS) die("too many target textures");
    targets[i] = texture;
  }
  return texture;
}

void SDL_DestroyTexture(SDL_Texture *texture) {
  for (int i = 0; i < TARGETS; i++)
    if (targets[i] == texture) targets[i] = NULL;
  REAL(SDL_DestroyTexture)(texture);
}

static void save_picture(SDL_Renderer *renderer, const char *path) {
  int w, h;
  if (SDL_GetRendererOutputSize(renderer, &w, &h)) die("output size");
  size_t size = (size_t)w * h * 4;
  /* In fullscreen SDL reads only the part that the game draws in, and puts it
   * in its place if given the rectangle of it all. */
  void *pixels = calloc(size, 1);
  if (!pixels) die("calloc");
  SDL_Rect all = {0, 0, w, h};
  if (SDL_RenderReadPixels(renderer, &all, SDL_PIXELFORMAT_ARGB8888, pixels,
                           w * 4))
    die("reading the picture");
  FILE *file = fopen(path, "wb");
  if (!file || fwrite(pixels, 1, size, file) != size || fclose(file))
    die("writing the picture");
  free(pixels);
}

static void lose_picture(SDL_Renderer *renderer) {
  SDL_Texture *target = SDL_GetRenderTarget(renderer);
  Uint8 r, g, b, a;
  SDL_GetRenderDrawColor(renderer, &r, &g, &b, &a);
  SDL_SetRenderDrawColor(renderer, 0, 0, 0, 0);
  for (int i = 0; i < TARGETS; i++)
    if (targets[i] && (SDL_SetRenderTarget(renderer, targets[i]) ||
                       SDL_RenderClear(renderer)))
      die("emptying a texture");
  SDL_SetRenderTarget(renderer, target);
  SDL_SetRenderDrawColor(renderer, r, g, b, a);
  SDL_Event event = {.type = SDL_RENDER_TARGETS_RESET};
  if (SDL_PushEvent(&event) != 1) die("sending the event of the loss");
}

void SDL_RenderPresent(SDL_Renderer *renderer) {
  const char *path = getenv("PICTURE");
  if (path) save_picture(renderer, path);
  REAL(SDL_RenderPresent)(renderer);
  presents++;
  if (is_at("EXPOSE")) {
    SDL_Event event = {.type = SDL_WINDOWEVENT};
    event.window.event = SDL_WINDOWEVENT_EXPOSED;
    event.window.windowID = SDL_GetWindowID(SDL_RenderGetWindow(renderer));
    if (SDL_PushEvent(&event) != 1) die("sending the event of the exposure");
  }
  if (is_at("LOSE")) lose_picture(renderer);
  if (is_at("MOVE")) {
    /* SDL sizes no window in fullscreen, so the window leaves it here,
     * of which the game learns only the size. */
    SDL_Window *window = SDL_RenderGetWindow(renderer);
    if (SDL_SetWindowFullscreen(window, 0)) die("leaving fullscreen");
    SDL_SetWindowSize(window, 1024, 768);
  }
}
