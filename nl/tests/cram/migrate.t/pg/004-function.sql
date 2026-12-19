create or replace function bump_tier(p_id int) returns void language sql as $$
  update clients set tier = tier + 1 where id = p_id;
$$;
