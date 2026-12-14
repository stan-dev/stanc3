functions {
  void alignas(int asm) {
    
  }
  void alignof(int char) {
    
  }
  int and(int STAN_MAJOR) {
    return STAN_MAJOR;
  }
  void and_eq(real STAN_MINOR) {
    
  }
  void asm(vector class) {
    
  }
  void bitand(int constexpr) {
    
  }
  void bitor() {
    
  }
  void bool() {
    
  }
  void case() {
    
  }
  void catch() {
    
  }
  void char() {
    
  }
  void char16_t() {
    
  }
  void char32_t() {
    
  }
}
data {
  int class;
  real compl;
  real const;
  int constexpr;
  real const_cast;
  real decltype;
  real default;
  complex delete;
  array[class] real do;
  complex_vector[2] double;
  tuple(real, complex) dynamic_cast;
  array[2] tuple(array[constexpr] real, complex) enum;
}
parameters {
  real explicit;
  real float;
  real friend;
  real goto;
  real inline;
  real long;
  real mutable;
  real namespace;
  real new;
  real noexcept;
  complex not;
  array[2] real not_eq;
  complex_vector[2] nullptr;
  tuple(real, complex) operator;
  array[2] tuple(array[3] real, complex) or;
}
model {
  real or_eq;
  real private;
  real protected;
  real public;
  real register;
  real reinterpret_cast;
  real short;
  real signed;
  real sizeof;
  real static_assert;
  real static_cast;
  real switch;
  real template;
  real this;
  real thread_local;
}
generated quantities {
  real throw;
  real try;
  real typeid;
  real typename;
  real union;
  real unsigned;
  real using;
  real virtual;
  real volatile;
  real wchar_t;
  real xor;
  real xor_eq;
  real fvar;
  real STAN_MATH_MAJOR;
  real STAN_MATH_MINOR;
  real STAN_MATH_PATCH;
  
  for (STAN_MAJOR in 1 : 2) {
    int STAN_MINOR = 3;
    int STAN_PATCH = STAN_MINOR;
    alignas(STAN_PATCH);
    STAN_MINOR = and(STAN_PATCH);
  }
  
  int BSD;
  int BSD4_2;
  int BSD4_3;
  int BSD4_4;
  int EMSCRIPTEN;
  int hpux;
  int sun;
  int linux;
  int VMS;
  int i386;
  int mips;
}
