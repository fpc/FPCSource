{ %opt=-Miso }
program p;
var f: text;
begin
    rewrite(f);
    f^ := 'a';
    put(f);
    reset(f);
    if eof(f) then writeln('premature eof');
    writeln(f^);
    if eof(f) then writeln('premature eof');
    writeln(f^);
    if eof(f) then writeln('premature eof');
    get(f);
    { reset appends an end-of-line if the last line has none (ISO 7185, 6.6.5.2) }
    if eof(f) or not(eoln(f)) then begin writeln('eoln should be set, but isn''t'); halt(2); end;
    get(f);
    if eof(f) then writeln('eof correctly set') else begin writeln('eof should be set, but isn''t'); halt(1); end;
end.
