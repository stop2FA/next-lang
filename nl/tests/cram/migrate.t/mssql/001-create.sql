create table dbo.clients (id int not null primary key, name nvarchar(100) not null)
GO
create index ix_clients_name on dbo.clients (name)
