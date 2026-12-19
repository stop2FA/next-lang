begin;
update clients set tier = 2 where tier is null;
commit;
