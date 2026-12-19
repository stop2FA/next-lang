-- the new column is invalid when the batch compiles
alter table dbo.clients add tier int null
update dbo.clients set tier = 1
