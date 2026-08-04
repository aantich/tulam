type N04Hidden = exists (a:Type). { item:a };

function n04_escape(item:N04Hidden) =
    unpack item as (a, payload) in payload.item;
