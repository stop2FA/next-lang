create or alter procedure dbo.bump_tier @id int as
begin
  set nocount on
  update dbo.clients set tier = tier + 1 where id = @id
end
GO
