--- Stacked unloading for bale/pallet storage (PlaceableObjectStorage).
-- The base game only stacks an object on unload if its own max stack height
-- is above 1. This lifts that for objects that would otherwise spawn in one
-- layer, limited by the mod's maxSpawnHeight setting. The game loads pallets at
-- floor level, so upper layers are moved up once they have loaded.

ObjectStorageStacking = {}

-- extra space in metres between stacked unloads
ObjectStorageStacking.GAP_Y = 0.15
ObjectStorageStacking.GAP_XZ = 0.1

--- True if this list of areas is the unload area of a storage.
-- The same game function also lays out the decorative display inside the
-- storage, which we leave alone.
function ObjectStorageStacking.isUnloadArea(areas)
	local mission = g_currentMission
	if mission == nil or mission.placeableSystem == nil then
		return false
	end

	for _, placeable in ipairs(mission.placeableSystem.placeables) do
		local spec = placeable.spec_objectStorage
		if spec ~= nil and spec.objectSpawn ~= nil and spec.objectSpawn.area == areas then
			return true
		end
	end

	return false
end

function ObjectStorageStacking.getNextSpawnAreaAndOffset(superFunc, areas, areaIndex, offsetX, offsetY, offsetZ, nextOffsetX, nextOffsetZ, width, height, length, maxStackHeight, stackIndex, lastSuccess)
	if maxStackHeight <= 1.001 and height > 0 and ObjectStorageStacking.isUnloadArea(areas) then
		local maxSpawnHeight = SpawnPalletsStacked.config.maxSpawnHeight or 2.0
		-- ground layer plus however many more fit, same rule as production points
		maxStackHeight = 1 + SpawnPalletsStacked.getNumPalletLayers(height, maxSpawnHeight)

		-- spread them out a little: pallet loads can be bigger than the listed size
		height = height + ObjectStorageStacking.GAP_Y
		width = width + ObjectStorageStacking.GAP_XZ
		length = length + ObjectStorageStacking.GAP_XZ
	end

	return superFunc(areas, areaIndex, offsetX, offsetY, offsetZ, nextOffsetX, nextOffsetZ, width, height, length, maxStackHeight, stackIndex, lastSuccess)
end

if PlaceableObjectStorage ~= nil and PlaceableObjectStorage.getNextSpawnAreaAndOffset ~= nil then
	-- Plain wrapper on purpose: this game function takes no "self", so
	-- Utils.overwrittenFunction would pass the arguments in the wrong order.
	local original = PlaceableObjectStorage.getNextSpawnAreaAndOffset
	PlaceableObjectStorage.getNextSpawnAreaAndOffset = function(...)
		return ObjectStorageStacking.getNextSpawnAreaAndOffset(original, ...)
	end
	print("-- SpawnPalletsStacked: storage unload stacking enabled")
else
	print("-- SpawnPalletsStacked: storage unload function not found, storage stacking disabled")
end

-- Optional wait (ms) before each upper layer spawns. Raise it (e.g. 100) if
-- pallets ever shove each other while unloading.
ObjectStorageStacking.STACK_DELAY_MS = 0

function ObjectStorageStacking.onUpdate(placeable, superFunc, dt)
	local spec = placeable.spec_objectStorage
	local spawn = spec.objectSpawn

	if placeable.isServer and spawn.isActive and not spawn.overlapIsActive and spawn.overlapObjectCount == 0 then
		local pos = spawn.nextSpawnPosition

		if pos[2] > 0.01 then
			spawn.stackWait = (spawn.stackWait or 0) + dt
			if spawn.stackWait < ObjectStorageStacking.STACK_DELAY_MS then
				placeable:raiseActive()
				return
			end
		end
		spawn.stackWait = 0

		-- remember where this one belongs, the game loads pallets at floor level
		local x, y, z = localToWorld(spawn.area[spawn.spawnAreaIndex].startNode, pos[1], pos[2], pos[3])
		spawn.stackTargets = spawn.stackTargets or {}
		table.insert(spawn.stackTargets, {x = x, y = y, z = z, raised = pos[2] > 0.01})
	end

	return superFunc(placeable, dt)
end

if PlaceableObjectStorage ~= nil and PlaceableObjectStorage.onUpdate ~= nil then
	local originalUpdate = PlaceableObjectStorage.onUpdate
	PlaceableObjectStorage.onUpdate = function(placeable, dt)
		return ObjectStorageStacking.onUpdate(placeable, originalUpdate, dt)
	end

	local originalSpawned = PlaceableObjectStorage.onObjectFromStorageSpawned
	PlaceableObjectStorage.onObjectFromStorageSpawned = function(placeable, object)
		ObjectStorageStacking.raiseToTarget(placeable, object)
		return originalSpawned(placeable, object)
	end
end

--- Move a freshly loaded pallet up to its layer.
function ObjectStorageStacking.raiseToTarget(placeable, object)
	local targets = placeable.spec_objectStorage.objectSpawn.stackTargets
	if targets == nil or object == nil or object.rootNode == nil then
		return
	end

	local x, y, z = getWorldTranslation(object.rootNode)

	-- oldest request for this spot; loads can finish in between other columns
	for i, target in ipairs(targets) do
		if math.abs(target.x - x) < 0.3 and math.abs(target.z - z) < 0.3 then
			table.remove(targets, i)

			-- only pallets (vehicles) that ended up below their layer
			if target.raised and target.y - y > 0.1 and object.setAbsolutePosition ~= nil then
				local rx, ry, rz = getWorldRotation(object.rootNode)
				object:removeFromPhysics()
				object:setAbsolutePosition(target.x, target.y, target.z, rx, ry, rz)
				object:addToPhysics()
			end
			return
		end
	end
end
