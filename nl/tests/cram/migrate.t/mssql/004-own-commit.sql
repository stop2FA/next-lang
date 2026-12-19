begin tran
update dbo.clients set tier = 2 where tier is null
commit tran
