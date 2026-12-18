/* ABI C MediaPipe Tasks 1.2.3, figée par l'empreinte dans models.ml.
   Les coordonnées sont normalisées par la largeur et la hauteur du capteur. */
#define CAML_NAME_SPACE
#include <caml/alloc.h>
#include <caml/bigarray.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <caml/threads.h>
#include <dlfcn.h>
#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <string.h>

typedef struct {
  const char *buffer;
  unsigned size;
  const char *path;
  int fd, delegate, environment, system;
  const char *version, *ca, *app, *app_version, *npu;
} BaseOptions;
typedef struct {
  BaseOptions base;
  int mode;
  float face, face_nms, face_presence, hand, pose, pose_nms, pose_presence;
  bool expressions, mask;
  void (*callback)(void);
} Options;
typedef struct {
  float x, y, z;
  bool has_visibility;
  float visibility;
  bool has_presence;
  float presence;
  const char *name;
} Landmark;
typedef struct { Landmark *points; uint32_t count; } List;
typedef struct {
  List face, pose, world, left, right, world_left, world_right, expressions;
  void *mask;
} Result;

static int (*create)(Options *, void **, char **);
static int (*image)(int, int, int, const uint8_t *, int, void **, char **);
static int (*detect)(void *, void *, void *, int64_t, Result *, char **);
static int (*close_task)(void *, char **);
static void (*free_image)(void *), (*free_result)(Result *), (*free_error)(char *);
static void *library;

static void error(char *msg) {
  char text[512];
  snprintf(text, sizeof text, "MediaPipe : %s", msg ? msg : "erreur");
  if (msg) free_error(msg);
  caml_failwith(text);
}

#define BIND(fn, name) do { fn = dlsym(library, name); if (!fn) caml_failwith(name); } while (0)
#define Handle(v) (*(void **)Data_abstract_val(v))

CAMLprim value bgcam_holistic_create(value path, value model) {
  CAMLparam2(path, model);
  CAMLlocal1(handle);
  if (!library) library = dlopen(String_val(path), RTLD_NOW | RTLD_LOCAL);
  if (!library) caml_failwith(dlerror());
  BIND(create, "MpHolisticLandmarkerCreate");
  BIND(image, "MpImageCreateFromUint8Data");
  BIND(detect, "MpHolisticLandmarkerDetectForVideo");
  BIND(free_image, "MpImageFree");
  BIND(free_result, "MpHolisticLandmarkerCloseResult");
  BIND(free_error, "MpErrorFree");
  BIND(close_task, "MpHolisticLandmarkerClose");
  handle = caml_alloc(1, Abstract_tag);
  Options opts = { .base = {.path=String_val(model), .fd=-1}, .mode=2,
    .face=.5, .face_nms=.3, .face_presence=.5, .hand=.5,
    .pose=.5, .pose_nms=.3, .pose_presence=.5 };
  char *msg = NULL;
  if (create(&opts, &Handle(handle), &msg)) error(msg);
  CAMLreturn(handle);
}

CAMLprim value bgcam_holistic_close(value handle) {
  char *msg = NULL;
  if (Handle(handle) && close_task(Handle(handle), &msg)) error(msg);
  Handle(handle) = NULL;
  return Val_unit;
}

static void copy(float *out, List list, unsigned size) {
  for (unsigned i = 0; i < size && i < list.count; ++i) {
    Landmark p = list.points[i];
    out[i*3] = p.x;
    out[i*3+1] = p.y;
    out[i*3+2] = p.has_visibility ? p.visibility : 1.f;
  }
}

CAMLprim value bgcam_holistic_run(value handle, value pixels, value dims,
                                 value time, value output) {
  CAMLparam5(handle, pixels, dims, time, output);
  int w = Int_val(Field(dims,0)), h = Int_val(Field(dims,1));
  int64_t ms = Long_val(time);
  void *task = Handle(handle), *img = NULL;
  char *msg = NULL;
  Result result = {0};
  uint8_t *rgb = Caml_ba_data_val(pixels);
  float *out = Caml_ba_data_val(output);
  const int count = 3*(33+21+21+478);
  if (!task || w<=0 || h<=0 || (int64_t)w*h > INT32_MAX/3 ||
      Caml_ba_array_val(pixels)->dim[0] != w*h*3 ||
      Caml_ba_array_val(output)->dim[0] != count)
    caml_invalid_argument("holistic");
  caml_enter_blocking_section();
  int status = image(1,w,h,rgb,w*h*3,&img,&msg);
  if (!status) {
    status = detect(task,img,NULL,ms,&result,&msg);
    free_image(img);
  }
  if (!status) {
    memset(out,0,count*sizeof(float));
    copy(out,result.pose,33);
    copy(out+33*3,result.left,21);
    copy(out+54*3,result.right,21);
    copy(out+75*3,result.face,478);
    free_result(&result);
  }
  caml_leave_blocking_section();
  if (status) error(msg);
  CAMLreturn(Val_unit);
}
