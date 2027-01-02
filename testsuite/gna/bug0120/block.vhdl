entity block_comment is
end block_comment;

architecture behav of block_comment is
begin
        /* first */ assert true;
 /* second */ assert true;
                  assert true; /* two
  lines */ assert true;
end behav;
