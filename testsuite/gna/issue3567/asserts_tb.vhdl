entity asserts is
  generic (
    param_b : positive := 7;
    function subprogram return boolean
  );
end entity asserts;

architecture demo of asserts is
begin
  assert 20 >= param_b
    report "something"
    severity failure;

  process
  begin
    assert subprogram report "subprogram" severity failure;
    assert not subprogram report "assertion in an instance" severity note;
    wait;
  end process;
end architecture demo;

entity asserts_tb is
  generic (
    param_b : positive := 7
  );
end entity asserts_tb;

architecture test of asserts_tb is
  function subprogram return boolean is
  begin
    return true;
  end function subprogram;
begin
  t : entity work.asserts
    generic map (
      param_b => param_b,
      subprogram => subprogram
    );
end architecture test;
