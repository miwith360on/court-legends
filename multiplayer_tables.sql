-- ============================================================
-- Court Legends online multiplayer: the table (run once)
--
-- In Supabase: open your project, click SQL Editor, New query, paste all of
-- this and click Run. Running it again is safe.
--
-- One row is one online game (a "room"). Both players' games read and update
-- it. The moves sit here until both are in, but only the R server ever reads
-- this table, so nobody can peek at the other player's pick from a browser.
-- ============================================================

create table if not exists public.cl_rooms (
  code           text primary key check (code ~ '^[A-Z0-9]{6}$'),   -- the 6-character room code
  status         text not null default 'waiting'
                 check (status in ('waiting', 'lobby', 'battle', 'done')),
  host_id        text not null,          -- a random id for the host's browser tab
  guest_id       text,                   -- a random id for the guest's browser tab
  host_name      text,
  guest_name     text,
  host_creature  text not null,          -- the host's creature (saved by R)
  guest_creature text,
  host_ready     boolean not null default false,
  guest_ready    boolean not null default false,
  host_seen      timestamptz,            -- last check-in (every 5 seconds)
  guest_seen     timestamptz,
  turn           integer not null default 0,   -- possession number
  offense        text check (offense in ('host', 'guest')),   -- who has the ball
  host_move      text,                   -- this possession's picks (cleared after each one)
  guest_move     text,
  state          text,                   -- score, stamina, play-by-play (saved by R)
  winner         text check (winner in ('host', 'guest')),
  end_reason     text,                   -- score, left, forfeit or cancelled
  created_at     timestamptz not null default now(),
  updated_at     timestamptz not null default now()
);

create index if not exists cl_rooms_created_at on public.cl_rooms (created_at);

-- Keep updated_at current on every change
create or replace function public.cl_rooms_touch() returns trigger
language plpgsql as $$
begin
  new.updated_at := now();
  return new;
end $$;

drop trigger if exists cl_rooms_touch on public.cl_rooms;
create trigger cl_rooms_touch before update on public.cl_rooms
  for each row execute function public.cl_rooms_touch();

-- Row level security: the game uses the anon (public) key, so it may read,
-- add and update rooms, and nothing else in your database. No deletes.
alter table public.cl_rooms enable row level security;

drop policy if exists "cl_rooms read"   on public.cl_rooms;
drop policy if exists "cl_rooms add"    on public.cl_rooms;
drop policy if exists "cl_rooms update" on public.cl_rooms;
create policy "cl_rooms read"   on public.cl_rooms for select to anon using (true);
create policy "cl_rooms add"    on public.cl_rooms for insert to anon with check (true);
create policy "cl_rooms update" on public.cl_rooms for update to anon using (true) with check (true);

-- Optional clean-up: old rooms aren't needed once the game is over.
-- Run this by hand whenever you like (it keeps the last day of games):
--   delete from public.cl_rooms where created_at < now() - interval '1 day';
