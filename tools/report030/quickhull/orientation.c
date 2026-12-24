#include <caml/mlvalues.h>
CAMLprim value orient(value x,value y,value i,value j,value k) {
  long a=Long_val(i),b=Long_val(j),c=Long_val(k);
  #define diff(v,t) ((__int128)Long_val(Field(v,t))-Long_val(Field(v,a)))
  __int128 d=diff(x,b)*diff(y,c)-diff(y,b)*diff(x,c);
  return Val_long((d>0)-(d<0));
}
