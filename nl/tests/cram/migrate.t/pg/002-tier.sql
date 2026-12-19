alter table clients add column tier int;
update clients set tier = 1;
