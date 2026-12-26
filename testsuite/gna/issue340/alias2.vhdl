package pkg_test is
  type test is (foo, bar);
  type t2 is (foo, bar);
  alias test is t2;
end;
