package pkg is
  type cnt is protected
    procedure clear;
    procedure set (v : integer);
    procedure set (s : string);
    impure function get return integer;
    impure function exchange (v : integer) return integer;
  end protected;
end package;
package body pkg is
  type cnt is protected body
    variable val : integer := 7;
    procedure clear is begin val := 0; end;
    procedure set (v : integer) is begin val := v; end;
    procedure set (s : string) is begin val := s'length; end;
    impure function get return integer is begin return val; end;
    impure function exchange (v : integer) return integer is
      variable r : integer;
    begin
      r := val; val := v; return r;
    end;
  end protected body;
end package body;

use work.pkg.all;
package wrapper is
  shared variable c1, c2 : cnt;
  alias clear1 is c1.clear [];
  alias set1 is c1.set [integer];
  alias set1 is c1.set [string];
  alias get1 is c1.get [return integer];
  alias xchg1 is c1.exchange [integer return integer];
  alias get2 is c2.get [return integer];
  alias set2 is c2.set [integer];
end package;

entity prot_alias01 is end;
use work.wrapper.all;
architecture a of prot_alias01 is
begin
  process
    alias clr is work.wrapper.c2.clear [];
    procedure clear1 (v : integer) is begin null; end;
  begin
    assert get1 = 7 and get2 = 7 severity failure;
    set1 (5);
    assert get1 = 5 and get2 = 7 severity failure;
    assert xchg1 (3) = 5 severity failure;
    set2 (9);
    assert work.wrapper.get1 = 3 and work.wrapper.get2 = 9 severity failure;
    set1 ("abcdef");
    assert get1 + get2 = 15 severity failure;
    clr;
    assert get1 = 6 and get2 = 0 severity failure;
    work.wrapper.clear1;
    assert get1 = 0 severity failure;
    report "ok";
    wait;
  end process;
end;
