function fun0() {
  process.stdout.write("{%");
}

function fun1() {
  fun0();
  process.stdout.write("\n");
  fun0();
}

fun1();
