function fun0() {}

function fun1() {
  fun0();
  process.stdout.write("C");
}

fun1();
