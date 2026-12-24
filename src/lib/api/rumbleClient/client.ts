// This file is auto-generated. Do not edit manually.
// @generated
/* eslint-disable */
// biome-ignore-all lint: This file is auto-generated
// biome-ignore-all assist: This file is auto-generated
// biome-ignore-all syntax: This file is auto-generated
import { urqlClient } from "../client";
import { Client, fetchExchange } from '@urql/core';
import { cacheExchange } from '@urql/exchange-graphcache';
import { nativeDateExchange } from '@m1212e/rumble/client';
import { schema } from './schema';
import { makeLiveQuery, makeMutation, makeSubscription, makeQuery } from '@m1212e/rumble/client';

export type Address = {
  countryCode: String | null,
  locality: String | null,
  postalCode: String | null,
  region: String | null,
  streetAddress: String | null    
};
		
export type AddressInput = {
  countryCode: String,
  locality?: String | null | undefined,
  postalCode?: String | null | undefined,
  region?: String | null | undefined,
  streetAddress: String    
};
		
export type BigInt = unknown;
		
export type BigIntWhereInputArgument = {
  AND?: BigIntWhereInputArgument[] | undefined,
  NOT?: BigIntWhereInputArgument | null | undefined,
  OR?: BigIntWhereInputArgument[] | undefined,
  eq?: BigInt | null | undefined,
  gt?: BigInt | null | undefined,
  gte?: BigInt | null | undefined,
  in?: BigInt[] | undefined,
  isNotNull?: Boolean | null | undefined,
  isNull?: Boolean | null | undefined,
  lt?: BigInt | null | undefined,
  lte?: BigInt | null | undefined,
  ne?: BigInt | null | undefined,
  notIn?: BigInt[] | undefined    
};
		
export type Boolean = boolean;
		
export type BooleanWhereInputArgument = {
  AND?: BooleanWhereInputArgument[] | undefined,
  NOT?: BooleanWhereInputArgument | null | undefined,
  OR?: BooleanWhereInputArgument[] | undefined,
  arrayContained?: Boolean[] | undefined,
  arrayContains?: Boolean[] | undefined,
  arrayOverlaps?: Boolean[] | undefined,
  eq?: Boolean | null | undefined,
  in?: Boolean[] | undefined,
  isNotNull?: Boolean | null | undefined,
  isNull?: Boolean | null | undefined,
  ne?: Boolean | null | undefined,
  notIn?: Boolean[] | undefined    
};
		
export type Bytes = unknown;
		
export type DateTime = Date;
		
export type DateTimeWhereInputArgument = {
  AND?: DateTimeWhereInputArgument[] | undefined,
  NOT?: DateTimeWhereInputArgument | null | undefined,
  OR?: DateTimeWhereInputArgument[] | undefined,
  arrayContained?: DateTime[] | undefined,
  arrayContains?: DateTime[] | undefined,
  arrayOverlaps?: DateTime[] | undefined,
  eq?: DateTime | null | undefined,
  gt?: DateTime | null | undefined,
  gte?: DateTime | null | undefined,
  in?: DateTime[] | undefined,
  isNotNull?: Boolean | null | undefined,
  isNull?: Boolean | null | undefined,
  lt?: DateTime | null | undefined,
  lte?: DateTime | null | undefined,
  ne?: DateTime | null | undefined,
  notIn?: DateTime[] | undefined    
};
		
export type DateWhereInputArgument = {
  AND?: DateWhereInputArgument[] | undefined,
  NOT?: DateWhereInputArgument | null | undefined,
  OR?: DateWhereInputArgument[] | undefined,
  arrayContained?: Date[] | undefined,
  arrayContains?: Date[] | undefined,
  arrayOverlaps?: Date[] | undefined,
  eq?: Date | null | undefined,
  gt?: Date | null | undefined,
  gte?: Date | null | undefined,
  ilike?: String | null | undefined,
  in?: Date[] | undefined,
  isNotNull?: Boolean | null | undefined,
  isNull?: Boolean | null | undefined,
  like?: String | null | undefined,
  lt?: Date | null | undefined,
  lte?: Date | null | undefined,
  ne?: Date | null | undefined,
  notIlike?: String | null | undefined,
  notIn?: Date[] | undefined,
  notLike?: String | null | undefined    
};
		
export type Editions = {
  events: (p?: {
    limit?: Int | null | undefined,
    offset?: Int | null | undefined,
    orderBy?: EventsOrderInputArgument | null | undefined,
    where?: EventsWhereInputArgument | null | undefined
  }) => Events[],
  id: Int,
  people: (p?: {
    limit?: Int | null | undefined,
    offset?: Int | null | undefined,
    orderBy?: PeopleOrderInputArgument | null | undefined,
    where?: PeopleWhereInputArgument | null | undefined
  }) => People[],
  project: ProjectEnum,
  roleAssignments: (p?: {
    limit?: Int | null | undefined,
    offset?: Int | null | undefined,
    orderBy?: RoleassignmentsOrderInputArgument | null | undefined,
    where?: RoleassignmentsWhereInputArgument | null | undefined
  }) => Roleassignments[],
  year: Int    
};
		
export type EditionsOrderInputArgument = {
  id?: SortingParameter | null | undefined,
  project?: SortingParameter | null | undefined,
  year?: SortingParameter | null | undefined    
};
		
export type EditionsWhereInputArgument = {
  AND?: EditionsWhereInputArgument[] | undefined,
  NOT?: EditionsWhereInputArgument | null | undefined,
  OR?: EditionsWhereInputArgument[] | undefined,
  events?: EventsWhereInputArgument | null | undefined,
  id?: IntWhereInputArgument | null | undefined,
  people?: PeopleWhereInputArgument | null | undefined,
  project?: ProjectEnum | null | undefined,
  roleAssignments?: RoleassignmentsWhereInputArgument | null | undefined,
  year?: IntWhereInputArgument | null | undefined    
};
		
export type EmailAddress = string;
		
export type EventkindEnum = "epl" | "konferenz" | "vbt";
		
export type Events = {
  days: (p?: {
    limit?: Int | null | undefined,
    offset?: Int | null | undefined,
    orderBy?: ScheduledaysOrderInputArgument | null | undefined,
    where?: ScheduledaysWhereInputArgument | null | undefined
  }) => Scheduledays[],
  drinksClosedAt: DateTime | null,
  edition: (p?: {
    orderBy?: EditionsOrderInputArgument | null | undefined,
    where?: EditionsWhereInputArgument | null | undefined
  }) => Editions,
  editionId: Int,
  groups: (p?: {
    limit?: Int | null | undefined,
    offset?: Int | null | undefined,
    orderBy?: GroupsOrderInputArgument | null | undefined,
    where?: GroupsWhereInputArgument | null | undefined
  }) => Groups[],
  id: Int,
  items: (p?: {
    limit?: Int | null | undefined,
    offset?: Int | null | undefined,
    orderBy?: ScheduleitemsOrderInputArgument | null | undefined,
    where?: ScheduleitemsWhereInputArgument | null | undefined
  }) => Scheduleitems[],
  kind: EventkindEnum,
  locations: (p?: {
    limit?: Int | null | undefined,
    offset?: Int | null | undefined,
    orderBy?: LocationsOrderInputArgument | null | undefined,
    where?: LocationsWhereInputArgument | null | undefined
  }) => Locations[],
  mutedWarnings: (p?: {
    limit?: Int | null | undefined,
    offset?: Int | null | undefined,
    orderBy?: MutedwarningsOrderInputArgument | null | undefined,
    where?: MutedwarningsWhereInputArgument | null | undefined
  }) => Mutedwarnings[],
  name: String | null,
  project: String,
  shuttleAlertChannel: String | null,
  shuttleLateMinutes: Int,
  shuttleSlack: ShuttleslackEnum,
  shuttleSlackLead: Int,
  vehicles: (p?: {
    limit?: Int | null | undefined,
    offset?: Int | null | undefined,
    orderBy?: VehiclesOrderInputArgument | null | undefined,
    where?: VehiclesWhereInputArgument | null | undefined
  }) => Vehicles[],
  year: Int    
};
		
export type EventsOrderInputArgument = {
  drinksClosedAt?: SortingParameter | null | undefined,
  editionId?: SortingParameter | null | undefined,
  id?: SortingParameter | null | undefined,
  kind?: SortingParameter | null | undefined,
  name?: SortingParameter | null | undefined,
  shuttleAlertChannel?: SortingParameter | null | undefined,
  shuttleLateMinutes?: SortingParameter | null | undefined,
  shuttleSlack?: SortingParameter | null | undefined,
  shuttleSlackLead?: SortingParameter | null | undefined    
};
		
export type EventsWhereInputArgument = {
  AND?: EventsWhereInputArgument[] | undefined,
  NOT?: EventsWhereInputArgument | null | undefined,
  OR?: EventsWhereInputArgument[] | undefined,
  days?: ScheduledaysWhereInputArgument | null | undefined,
  drinksClosedAt?: DateTimeWhereInputArgument | null | undefined,
  edition?: EditionsWhereInputArgument | null | undefined,
  editionId?: IntWhereInputArgument | null | undefined,
  groups?: GroupsWhereInputArgument | null | undefined,
  id?: IntWhereInputArgument | null | undefined,
  items?: ScheduleitemsWhereInputArgument | null | undefined,
  kind?: EventkindEnum | null | undefined,
  locations?: LocationsWhereInputArgument | null | undefined,
  mutedWarnings?: MutedwarningsWhereInputArgument | null | undefined,
  name?: StringWhereInputArgument | null | undefined,
  shuttleAlertChannel?: StringWhereInputArgument | null | undefined,
  shuttleLateMinutes?: IntWhereInputArgument | null | undefined,
  shuttleSlack?: ShuttleslackEnum | null | undefined,
  shuttleSlackLead?: IntWhereInputArgument | null | undefined,
  vehicles?: VehiclesWhereInputArgument | null | undefined    
};
		
export type Float = number;
		
export type FloatWhereInputArgument = {
  AND?: FloatWhereInputArgument[] | undefined,
  NOT?: FloatWhereInputArgument | null | undefined,
  OR?: FloatWhereInputArgument[] | undefined,
  arrayContained?: Float[] | undefined,
  arrayContains?: Float[] | undefined,
  arrayOverlaps?: Float[] | undefined,
  eq?: Float | null | undefined,
  gt?: Float | null | undefined,
  gte?: Float | null | undefined,
  ilike?: String | null | undefined,
  in?: Float[] | undefined,
  isNotNull?: Boolean | null | undefined,
  isNull?: Boolean | null | undefined,
  like?: String | null | undefined,
  lt?: Float | null | undefined,
  lte?: Float | null | undefined,
  ne?: Float | null | undefined,
  notIlike?: String | null | undefined,
  notIn?: Float[] | undefined,
  notLike?: String | null | undefined    
};
		
export type GeocodeResult = {
  lat: Float,
  lng: Float,
  name: String    
};
		
export type Groupmembers = {
  group: (p?: {
    orderBy?: GroupsOrderInputArgument | null | undefined,
    where?: GroupsWhereInputArgument | null | undefined
  }) => Groups,
  groupId: Int,
  id: Int,
  person: (p?: {
    orderBy?: PeopleOrderInputArgument | null | undefined,
    where?: PeopleWhereInputArgument | null | undefined
  }) => People,
  personId: Int    
};
		
export type GroupmembersOrderInputArgument = {
  groupId?: SortingParameter | null | undefined,
  id?: SortingParameter | null | undefined,
  personId?: SortingParameter | null | undefined    
};
		
export type GroupmembersWhereInputArgument = {
  AND?: GroupmembersWhereInputArgument[] | undefined,
  NOT?: GroupmembersWhereInputArgument | null | undefined,
  OR?: GroupmembersWhereInputArgument[] | undefined,
  group?: GroupsWhereInputArgument | null | undefined,
  groupId?: IntWhereInputArgument | null | undefined,
  id?: IntWhereInputArgument | null | undefined,
  person?: PeopleWhereInputArgument | null | undefined,
  personId?: IntWhereInputArgument | null | undefined    
};
		
export type Groups = {
  event: (p?: {
    orderBy?: EventsOrderInputArgument | null | undefined,
    where?: EventsWhereInputArgument | null | undefined
  }) => Events,
  eventId: Int,
  id: Int,
  members: (p?: {
    limit?: Int | null | undefined,
    offset?: Int | null | undefined,
    orderBy?: GroupmembersOrderInputArgument | null | undefined,
    where?: GroupmembersWhereInputArgument | null | undefined
  }) => Groupmembers[],
  name: String,
  scope: ScopeEnum    
};
		
export type GroupsOrderInputArgument = {
  eventId?: SortingParameter | null | undefined,
  id?: SortingParameter | null | undefined,
  name?: SortingParameter | null | undefined,
  scope?: SortingParameter | null | undefined    
};
		
export type GroupsWhereInputArgument = {
  AND?: GroupsWhereInputArgument[] | undefined,
  NOT?: GroupsWhereInputArgument | null | undefined,
  OR?: GroupsWhereInputArgument[] | undefined,
  event?: EventsWhereInputArgument | null | undefined,
  eventId?: IntWhereInputArgument | null | undefined,
  id?: IntWhereInputArgument | null | undefined,
  members?: GroupmembersWhereInputArgument | null | undefined,
  name?: StringWhereInputArgument | null | undefined,
  scope?: ScopeEnum | null | undefined    
};
		
export type ID = string;
		
export type IDWhereInputArgument = {
  AND?: IDWhereInputArgument[] | undefined,
  NOT?: IDWhereInputArgument | null | undefined,
  OR?: IDWhereInputArgument[] | undefined,
  arrayContained?: ID[] | undefined,
  arrayContains?: ID[] | undefined,
  arrayOverlaps?: ID[] | undefined,
  eq?: ID | null | undefined,
  gt?: ID | null | undefined,
  gte?: ID | null | undefined,
  ilike?: String | null | undefined,
  in?: ID[] | undefined,
  isNotNull?: Boolean | null | undefined,
  isNull?: Boolean | null | undefined,
  like?: String | null | undefined,
  lt?: ID | null | undefined,
  lte?: ID | null | undefined,
  ne?: ID | null | undefined,
  notIlike?: String | null | undefined,
  notIn?: ID[] | undefined,
  notLike?: String | null | undefined    
};
		
export type Int = number;
		
export type IntWhereInputArgument = {
  AND?: IntWhereInputArgument[] | undefined,
  NOT?: IntWhereInputArgument | null | undefined,
  OR?: IntWhereInputArgument[] | undefined,
  arrayContained?: Int[] | undefined,
  arrayContains?: Int[] | undefined,
  arrayOverlaps?: Int[] | undefined,
  eq?: Int | null | undefined,
  gt?: Int | null | undefined,
  gte?: Int | null | undefined,
  ilike?: String | null | undefined,
  in?: Int[] | undefined,
  isNotNull?: Boolean | null | undefined,
  isNull?: Boolean | null | undefined,
  like?: String | null | undefined,
  lt?: Int | null | undefined,
  lte?: Int | null | undefined,
  ne?: Int | null | undefined,
  notIlike?: String | null | undefined,
  notIn?: Int[] | undefined,
  notLike?: String | null | undefined    
};
		
export type ItemPerson = {
  driver?: Boolean | null | undefined,
  id: Int,
  responsible?: Boolean | null | undefined    
};
		
export type JSON = any;
		
export type JSONWhereInputArgument = {
  AND?: JSONWhereInputArgument[] | undefined,
  NOT?: JSONWhereInputArgument | null | undefined,
  OR?: JSONWhereInputArgument[] | undefined,
  arrayContained?: JSON[] | undefined,
  arrayContains?: JSON[] | undefined,
  arrayOverlaps?: JSON[] | undefined,
  eq?: JSON | null | undefined,
  in?: JSON[] | undefined,
  isNotNull?: Boolean | null | undefined,
  isNull?: Boolean | null | undefined,
  ne?: JSON | null | undefined,
  notIn?: JSON[] | undefined    
};
		
export type Locale = string;
		
export type Locations = {
  address: String | null,
  children: (p?: {
    limit?: Int | null | undefined,
    offset?: Int | null | undefined,
    orderBy?: LocationsOrderInputArgument | null | undefined,
    where?: LocationsWhereInputArgument | null | undefined
  }) => Locations[],
  dayStarts: (p?: {
    limit?: Int | null | undefined,
    offset?: Int | null | undefined,
    orderBy?: PersondaystartsOrderInputArgument | null | undefined,
    where?: PersondaystartsWhereInputArgument | null | undefined
  }) => Persondaystarts[],
  event: (p?: {
    orderBy?: EventsOrderInputArgument | null | undefined,
    where?: EventsWhereInputArgument | null | undefined
  }) => Events,
  eventId: Int,
  id: Int,
  items: (p?: {
    limit?: Int | null | undefined,
    offset?: Int | null | undefined,
    orderBy?: ScheduleitemsOrderInputArgument | null | undefined,
    where?: ScheduleitemsWhereInputArgument | null | undefined
  }) => Scheduleitems[],
  lat: Float | null,
  lng: Float | null,
  name: String,
  parent: (p?: {
    orderBy?: LocationsOrderInputArgument | null | undefined,
    where?: LocationsWhereInputArgument | null | undefined
  }) => Locations | null,
  parentId: Int | null,
  scope: ScopeEnum,
  shuttlesFrom: (p?: {
    limit?: Int | null | undefined,
    offset?: Int | null | undefined,
    orderBy?: ScheduleitemsOrderInputArgument | null | undefined,
    where?: ScheduleitemsWhereInputArgument | null | undefined
  }) => Scheduleitems[]    
};
		
export type LocationsOrderInputArgument = {
  address?: SortingParameter | null | undefined,
  eventId?: SortingParameter | null | undefined,
  id?: SortingParameter | null | undefined,
  lat?: SortingParameter | null | undefined,
  lng?: SortingParameter | null | undefined,
  name?: SortingParameter | null | undefined,
  parentId?: SortingParameter | null | undefined,
  scope?: SortingParameter | null | undefined    
};
		
export type LocationsWhereInputArgument = {
  AND?: LocationsWhereInputArgument[] | undefined,
  NOT?: LocationsWhereInputArgument | null | undefined,
  OR?: LocationsWhereInputArgument[] | undefined,
  address?: StringWhereInputArgument | null | undefined,
  children?: LocationsWhereInputArgument | null | undefined,
  dayStarts?: PersondaystartsWhereInputArgument | null | undefined,
  event?: EventsWhereInputArgument | null | undefined,
  eventId?: IntWhereInputArgument | null | undefined,
  id?: IntWhereInputArgument | null | undefined,
  items?: ScheduleitemsWhereInputArgument | null | undefined,
  lat?: FloatWhereInputArgument | null | undefined,
  lng?: FloatWhereInputArgument | null | undefined,
  name?: StringWhereInputArgument | null | undefined,
  parent?: LocationsWhereInputArgument | null | undefined,
  parentId?: IntWhereInputArgument | null | undefined,
  scope?: ScopeEnum | null | undefined,
  shuttlesFrom?: ScheduleitemsWhereInputArgument | null | undefined    
};
		
export type MessageEntry = {
  include: Boolean,
  kind: String,
  matchQuality: String,
  matchScore: Float,
  matchedBy: String,
  messageBody: String,
  messageHead: String,
  nItems: Int,
  nameSlack: String | null,
  personId: Int,
  personName: String,
  plan: String,
  slackId: String | null    
};
		
export type Mutation = {
  addDrinkStroke: (p: {
    drinkId: Int,
    personId?: Int | null | undefined
  }) => Int,
  copyDayStarts: (p: {
    fromDayId: Int,
    toDayId: Int
  }) => Boolean,
  copyEvent: (p: {
    days: Int,
    kind: String,
    name?: String | null | undefined,
    project: String,
    sourceId: Int,
    withPeople: Boolean,
    year: Int
  }) => Events,
  createCalendarLink: (p: {
    eventId: Int
  }) => String,
  createDay: (p: {
    date?: String | null | undefined,
    eventId: Int,
    label: String,
    planning?: Boolean | null | undefined
  }) => Scheduledays,
  createEvent: (p: {
    kind: String,
    name?: String | null | undefined,
    project: String,
    year: Int
  }) => Events,
  createGroup: (p: {
    eventId: Int,
    name: String
  }) => Groups,
  createItem: (p: {
    chore?: Boolean | null | undefined,
    dayIds: Int[],
    endTime?: String | null | undefined,
    fromLocationId?: Int | null | undefined,
    info?: Boolean | null | undefined,
    locationId?: Int | null | undefined,
    needed?: Int | null | undefined,
    people?: ItemPerson[] | null | undefined,
    shuttleDetail?: String | null | undefined,
    teamInfo?: Boolean | null | undefined,
    time?: String | null | undefined,
    timeNote?: String | null | undefined,
    title: String,
    vehicleId?: Int | null | undefined
  }) => Int[],
  createLocation: (p: {
    address?: String | null | undefined,
    eventId: Int,
    lat?: Float | null | undefined,
    lng?: Float | null | undefined,
    name: String
  }) => Locations,
  createPerson: (p: {
    email?: String | null | undefined,
    eventId: Int,
    name: String,
    noDriving?: Boolean | null | undefined
  }) => People,
  createRole: (p: {
    name: String,
    permissions: String[]
  }) => Roles,
  createRoleAssignment: (p: {
    editionId?: Int | null | undefined,
    email: String,
    roleId: Int
  }) => Roleassignments,
  createRoleAssignments: (p: {
    editionId?: Int | null | undefined,
    emails: String[],
    roleId: Int
  }) => JSON,
  createVehicle: (p: {
    availableFrom?: String | null | undefined,
    availableUntil?: String | null | undefined,
    eventId: Int,
    icon?: String | null | undefined,
    name: String,
    plate?: String | null | undefined,
    seats: Int
  }) => Int,
  deleteCalendarLink: (p: {
    eventId: Int
  }) => Boolean,
  deleteDay: (p: {
    id: Int
  }) => Boolean,
  deleteDrink: (p: {
    id: Int
  }) => Boolean,
  deleteEvent: (p: {
    id: Int
  }) => Boolean,
  deleteGroup: (p: {
    id: Int
  }) => Boolean,
  deleteItem: (p: {
    all?: Boolean | null | undefined,
    id: Int
  }) => Boolean,
  deleteLocation: (p: {
    id: Int
  }) => Boolean,
  deletePerson: (p: {
    id: Int
  }) => Boolean,
  deleteRole: (p: {
    id: Int
  }) => Boolean,
  deleteRoleAssignment: (p: {
    id: Int
  }) => Boolean,
  deleteVehicle: (p: {
    id: Int
  }) => Boolean,
  importFromSlack: (p: {
    channel: String,
    eventId: Int,
    groupId?: Int | null | undefined,
    slackIds: String[]
  }) => JSON,
  importMasterplan: (p: {
    eventId: Int,
    payload: JSON
  }) => JSON,
  mergePerson: (p: {
    id: Int,
    intoId: Int
  }) => Boolean,
  muteWarning: (p: {
    eventId: Int,
    key: String,
    muted: Boolean
  }) => Boolean,
  refreshSlack: (p?: {
    workspace?: String | null | undefined
  }) => SlackStatus,
  removeDrinkStroke: (p: {
    id: Int
  }) => Boolean,
  renameGroup: (p: {
    id: Int,
    name: String
  }) => Boolean,
  restoreFromTrash: (p: {
    eventId: Int,
    id: Int
  }) => Boolean,
  revertHistory: (p: {
    id: Int
  }) => Int,
  saveDrink: (p: {
    available: Boolean,
    eventId: Int,
    free: Boolean,
    id?: Int | null | undefined,
    name: String,
    priceCents?: Int | null | undefined
  }) => Int,
  sendMessages: (p: {
    dayId: Int,
    entries: SendEntry[],
    eventId: Int,
    test?: Boolean | null | undefined,
    workspace?: String | null | undefined
  }) => JSON,
  sendShuttleAlertTest: (p: {
    dayId: Int
  }) => Int,
  sendShuttleTest: (p: {
    itemId: Int,
    kind: String
  }) => Boolean,
  setAiConnectionBlocked: (p: {
    blocked: Boolean,
    id: Int
  }) => Boolean,
  setAssignment: (p: {
    assigned: Boolean,
    driver?: Boolean | null | undefined,
    itemId: Int,
    personId: Int
  }) => Boolean,
  setDayPlanning: (p: {
    id: Int,
    planning: Boolean
  }) => Boolean,
  setDayStarts: (p: {
    dayId: Int,
    locationId?: Int | null | undefined,
    personIds: Int[]
  }) => Boolean,
  setDrinksClosed: (p: {
    closed: Boolean,
    eventId: Int
  }) => Boolean,
  setGroupMember: (p: {
    groupId: Int,
    member: Boolean,
    personId: Int
  }) => Boolean,
  setGroupScope: (p: {
    id: Int,
    scope: String
  }) => Boolean,
  setLocationParent: (p: {
    id: Int,
    parentId?: Int | null | undefined
  }) => Boolean,
  setLocationScope: (p: {
    id: Int,
    scope: String
  }) => Boolean,
  setPersonSlack: (p: {
    eventId: Int,
    personId: Int,
    slackId?: String | null | undefined,
    workspace?: String | null | undefined
  }) => Boolean,
  setPresences: (p: {
    eventId: Int,
    personIds: Int[],
    presences: JSON
  }) => Boolean,
  setShuttleAlertChannel: (p: {
    channel: String,
    eventId: Int
  }) => Boolean,
  setShuttleArrived: (p: {
    arrived: Boolean,
    itemId: Int
  }) => Boolean,
  setShuttleDelay: (p: {
    itemId: Int,
    minutes: Int
  }) => Boolean,
  setShuttleDeparted: (p: {
    departed: Boolean,
    itemId: Int
  }) => Boolean,
  setShuttleLateMinutes: (p: {
    eventId: Int,
    minutes: Int
  }) => Boolean,
  setShuttleMissed: (p: {
    itemId: Int,
    missed: Boolean,
    personId: Int
  }) => Boolean,
  setShuttlePassenger: (p: {
    assigned: Boolean,
    itemId: Int,
    personId: Int
  }) => Boolean,
  setShuttleSlack: (p: {
    eventId: Int,
    leadMinutes: Int,
    mode: String
  }) => Boolean,
  splitTrip: (p: {
    itemId: Int,
    parts: SplitPartInput[]
  }) => Int[],
  syncSplit: (p: {
    endShift?: Int | null | undefined,
    fields: String[],
    itemId: Int,
    shift: Int
  }) => Boolean,
  updateDay: (p: {
    date?: String | null | undefined,
    id: Int,
    label: String
  }) => Boolean,
  updateEvent: (p: {
    id: Int,
    kind: String,
    name?: String | null | undefined,
    project: String,
    year: Int
  }) => Boolean,
  updateItem: (p: {
    base?: JSON | null | undefined,
    chore?: Boolean | null | undefined,
    dayId: Int,
    endTime?: String | null | undefined,
    fromLocationId?: Int | null | undefined,
    id: Int,
    info?: Boolean | null | undefined,
    locationId?: Int | null | undefined,
    needed?: Int | null | undefined,
    people?: ItemPerson[] | null | undefined,
    shuttleDetail?: String | null | undefined,
    teamInfo?: Boolean | null | undefined,
    time?: String | null | undefined,
    timeNote?: String | null | undefined,
    title: String,
    vehicleId?: Int | null | undefined
  }) => JSON | null,
  updateLocation: (p: {
    address?: String | null | undefined,
    id: Int,
    lat?: Float | null | undefined,
    lng?: Float | null | undefined,
    name?: String | null | undefined
  }) => Boolean,
  updatePerson: (p: {
    email?: String | null | undefined,
    id: Int,
    name?: String | null | undefined,
    noDriving?: Boolean | null | undefined
  }) => Boolean,
  updateRole: (p: {
    id: Int,
    name: String,
    permissions: String[]
  }) => Boolean,
  updateVehicle: (p: {
    availableFrom?: String | null | undefined,
    availableUntil?: String | null | undefined,
    icon?: String | null | undefined,
    id: Int,
    name: String,
    plate?: String | null | undefined,
    seats: Int
  }) => Boolean    
};
		
export type Mutedwarnings = {
  event: (p?: {
    orderBy?: EventsOrderInputArgument | null | undefined,
    where?: EventsWhereInputArgument | null | undefined
  }) => Events,
  eventId: Int,
  id: Int,
  key: String,
  mutedAt: DateTime,
  mutedBy: String | null    
};
		
export type MutedwarningsOrderInputArgument = {
  eventId?: SortingParameter | null | undefined,
  id?: SortingParameter | null | undefined,
  key?: SortingParameter | null | undefined,
  mutedAt?: SortingParameter | null | undefined,
  mutedBy?: SortingParameter | null | undefined    
};
		
export type MutedwarningsWhereInputArgument = {
  AND?: MutedwarningsWhereInputArgument[] | undefined,
  NOT?: MutedwarningsWhereInputArgument | null | undefined,
  OR?: MutedwarningsWhereInputArgument[] | undefined,
  event?: EventsWhereInputArgument | null | undefined,
  eventId?: IntWhereInputArgument | null | undefined,
  id?: IntWhereInputArgument | null | undefined,
  key?: StringWhereInputArgument | null | undefined,
  mutedAt?: DateTimeWhereInputArgument | null | undefined,
  mutedBy?: StringWhereInputArgument | null | undefined    
};
		
export type People = {
  alias: String | null,
  assignments: (p?: {
    limit?: Int | null | undefined,
    offset?: Int | null | undefined,
    orderBy?: ScheduleassignmentsOrderInputArgument | null | undefined,
    where?: ScheduleassignmentsWhereInputArgument | null | undefined
  }) => Scheduleassignments[],
  dayStarts: (p?: {
    limit?: Int | null | undefined,
    offset?: Int | null | undefined,
    orderBy?: PersondaystartsOrderInputArgument | null | undefined,
    where?: PersondaystartsWhereInputArgument | null | undefined
  }) => Persondaystarts[],
  edition: (p?: {
    orderBy?: EditionsOrderInputArgument | null | undefined,
    where?: EditionsWhereInputArgument | null | undefined
  }) => Editions,
  editionId: Int,
  email: String | null,
  id: Int,
  memberships: (p?: {
    limit?: Int | null | undefined,
    offset?: Int | null | undefined,
    orderBy?: GroupmembersOrderInputArgument | null | undefined,
    where?: GroupmembersWhereInputArgument | null | undefined
  }) => Groupmembers[],
  name: String,
  noDriving: Boolean,
  presences: JSON,
  slackId: ID | null,
  slackWorkspace: String | null    
};
		
export type PeopleOrderInputArgument = {
  editionId?: SortingParameter | null | undefined,
  email?: SortingParameter | null | undefined,
  id?: SortingParameter | null | undefined,
  name?: SortingParameter | null | undefined,
  noDriving?: SortingParameter | null | undefined,
  presences?: SortingParameter | null | undefined,
  slackId?: SortingParameter | null | undefined,
  slackWorkspace?: SortingParameter | null | undefined    
};
		
export type PeopleWhereInputArgument = {
  AND?: PeopleWhereInputArgument[] | undefined,
  NOT?: PeopleWhereInputArgument | null | undefined,
  OR?: PeopleWhereInputArgument[] | undefined,
  assignments?: ScheduleassignmentsWhereInputArgument | null | undefined,
  dayStarts?: PersondaystartsWhereInputArgument | null | undefined,
  edition?: EditionsWhereInputArgument | null | undefined,
  editionId?: IntWhereInputArgument | null | undefined,
  email?: StringWhereInputArgument | null | undefined,
  id?: IntWhereInputArgument | null | undefined,
  memberships?: GroupmembersWhereInputArgument | null | undefined,
  name?: StringWhereInputArgument | null | undefined,
  noDriving?: BooleanWhereInputArgument | null | undefined,
  presences?: JSONWhereInputArgument | null | undefined,
  slackId?: IDWhereInputArgument | null | undefined,
  slackWorkspace?: StringWhereInputArgument | null | undefined    
};
		
export type PersonName = string;
		
export type Persondaystarts = {
  day: (p?: {
    orderBy?: ScheduledaysOrderInputArgument | null | undefined,
    where?: ScheduledaysWhereInputArgument | null | undefined
  }) => Scheduledays,
  dayId: Int,
  id: Int,
  location: (p?: {
    orderBy?: LocationsOrderInputArgument | null | undefined,
    where?: LocationsWhereInputArgument | null | undefined
  }) => Locations,
  locationId: Int,
  person: (p?: {
    orderBy?: PeopleOrderInputArgument | null | undefined,
    where?: PeopleWhereInputArgument | null | undefined
  }) => People,
  personId: Int    
};
		
export type PersondaystartsOrderInputArgument = {
  dayId?: SortingParameter | null | undefined,
  id?: SortingParameter | null | undefined,
  locationId?: SortingParameter | null | undefined,
  personId?: SortingParameter | null | undefined    
};
		
export type PersondaystartsWhereInputArgument = {
  AND?: PersondaystartsWhereInputArgument[] | undefined,
  NOT?: PersondaystartsWhereInputArgument | null | undefined,
  OR?: PersondaystartsWhereInputArgument[] | undefined,
  day?: ScheduledaysWhereInputArgument | null | undefined,
  dayId?: IntWhereInputArgument | null | undefined,
  id?: IntWhereInputArgument | null | undefined,
  location?: LocationsWhereInputArgument | null | undefined,
  locationId?: IntWhereInputArgument | null | undefined,
  person?: PeopleWhereInputArgument | null | undefined,
  personId?: IntWhereInputArgument | null | undefined    
};
		
export type PhoneNumber = string;
		
export type ProjectEnum = "dmun" | "munbw" | "munsh";
		
export type Query = {
  aiCalls: (p: {
    all?: Boolean | null | undefined,
    eventId: Int
  }) => JSON,
  aiConnections: JSON,
  assignmentCounts: (p: {
    eventId: Int
  }) => JSON,
  buildMessages: (p: {
    changesSince?: String | null | undefined,
    dayId: Int,
    workspace?: String | null | undefined
  }) => MessageEntry[],
  chores: (p: {
    eventId: Int
  }) => JSON,
  dayStarts: (p: {
    dayId: Int
  }) => Persondaystarts[],
  days: (p: {
    eventId: Int
  }) => Scheduledays[],
  drinkList: (p: {
    eventId: Int
  }) => JSON,
  drivingRoute: (p: {
    fromLat: Float,
    fromLng: Float,
    toLat: Float,
    toLng: Float
  }) => JSON | null,
  edition: (p: {
    id: ID
  }) => Editions,
  editions: (p?: {
    limit?: Int | null | undefined,
    offset?: Int | null | undefined,
    orderBy?: EditionsOrderInputArgument | null | undefined,
    where?: EditionsWhereInputArgument | null | undefined
  }) => Editions[],
  events: () => Events[],
  geocode: (p: {
    q: String
  }) => GeocodeResult[],
  globalAdmins: String[],
  groups: (p: {
    eventId: Int
  }) => Groups[],
  history: (p: {
    id: Int,
    kind: String
  }) => JSON,
  items: (p: {
    dayId: Int
  }) => Scheduleitems[],
  lagebild: (p: {
    dayId: Int,
    minutes: Int,
    today: String
  }) => JSON,
  locations: (p: {
    eventId: Int
  }) => Locations[],
  myDrinks: (p: {
    eventId: Int
  }) => JSON | null,
  mySchedule: (p?: {
    eventId?: Int | null | undefined
  }) => JSON,
  outdatedPlans: (p: {
    eventId: Int
  }) => JSON,
  people: (p: {
    eventId: Int
  }) => People[],
  personSchedule: (p: {
    eventId: Int,
    personId: Int
  }) => JSON,
  roleAssignments: () => Roleassignments[],
  roles: () => Roles[],
  sendChecks: (p: {
    dayId: Int
  }) => JSON,
  shuttlePeople: (p: {
    itemId: Int
  }) => JSON,
  slackChannels: (p: {
    eventId: Int
  }) => JSON,
  slackImportPreview: (p: {
    channel: String,
    eventId: Int
  }) => JSON,
  slackStatus: (p?: {
    workspace?: String | null | undefined
  }) => SlackStatus,
  slackUsers: (p?: {
    workspace?: String | null | undefined
  }) => SlackUser[],
  transferDraft: (p: {
    itemId: Int
  }) => JSON,
  trash: (p: {
    eventId: Int
  }) => JSON,
  vehicleTrips: (p: {
    eventId: Int
  }) => JSON,
  vehicles: (p: {
    eventId: Int
  }) => Vehicles[]    
};
		
export type Roleassignments = {
  edition: (p?: {
    orderBy?: EditionsOrderInputArgument | null | undefined,
    where?: EditionsWhereInputArgument | null | undefined
  }) => Editions | null,
  editionId: Int | null,
  email: String,
  id: Int,
  role: (p?: {
    orderBy?: RolesOrderInputArgument | null | undefined,
    where?: RolesWhereInputArgument | null | undefined
  }) => Roles,
  roleId: Int    
};
		
export type RoleassignmentsOrderInputArgument = {
  editionId?: SortingParameter | null | undefined,
  email?: SortingParameter | null | undefined,
  id?: SortingParameter | null | undefined,
  roleId?: SortingParameter | null | undefined    
};
		
export type RoleassignmentsWhereInputArgument = {
  AND?: RoleassignmentsWhereInputArgument[] | undefined,
  NOT?: RoleassignmentsWhereInputArgument | null | undefined,
  OR?: RoleassignmentsWhereInputArgument[] | undefined,
  edition?: EditionsWhereInputArgument | null | undefined,
  editionId?: IntWhereInputArgument | null | undefined,
  email?: StringWhereInputArgument | null | undefined,
  id?: IntWhereInputArgument | null | undefined,
  role?: RolesWhereInputArgument | null | undefined,
  roleId?: IntWhereInputArgument | null | undefined    
};
		
export type Roles = {
  assignments: (p?: {
    limit?: Int | null | undefined,
    offset?: Int | null | undefined,
    orderBy?: RoleassignmentsOrderInputArgument | null | undefined,
    where?: RoleassignmentsWhereInputArgument | null | undefined
  }) => Roleassignments[],
  id: Int,
  name: String,
  permissions: String[]    
};
		
export type RolesOrderInputArgument = {
  id?: SortingParameter | null | undefined,
  name?: SortingParameter | null | undefined,
  permissions?: SortingParameter | null | undefined    
};
		
export type RolesWhereInputArgument = {
  AND?: RolesWhereInputArgument[] | undefined,
  NOT?: RolesWhereInputArgument | null | undefined,
  OR?: RolesWhereInputArgument[] | undefined,
  assignments?: RoleassignmentsWhereInputArgument | null | undefined,
  id?: IntWhereInputArgument | null | undefined,
  name?: StringWhereInputArgument | null | undefined,
  permissions?: StringArrayWhereInputArgument | null | undefined    
};
		
export type Scheduleassignments = {
  addedLive: Boolean,
  driver: Boolean,
  id: Int,
  item: (p?: {
    orderBy?: ScheduleitemsOrderInputArgument | null | undefined,
    where?: ScheduleitemsWhereInputArgument | null | undefined
  }) => Scheduleitems,
  itemId: Int,
  missed: Boolean,
  person: (p?: {
    orderBy?: PeopleOrderInputArgument | null | undefined,
    where?: PeopleWhereInputArgument | null | undefined
  }) => People,
  personId: Int,
  responsible: Boolean    
};
		
export type ScheduleassignmentsOrderInputArgument = {
  addedLive?: SortingParameter | null | undefined,
  driver?: SortingParameter | null | undefined,
  id?: SortingParameter | null | undefined,
  itemId?: SortingParameter | null | undefined,
  missed?: SortingParameter | null | undefined,
  personId?: SortingParameter | null | undefined,
  responsible?: SortingParameter | null | undefined    
};
		
export type ScheduleassignmentsWhereInputArgument = {
  AND?: ScheduleassignmentsWhereInputArgument[] | undefined,
  NOT?: ScheduleassignmentsWhereInputArgument | null | undefined,
  OR?: ScheduleassignmentsWhereInputArgument[] | undefined,
  addedLive?: BooleanWhereInputArgument | null | undefined,
  driver?: BooleanWhereInputArgument | null | undefined,
  id?: IntWhereInputArgument | null | undefined,
  item?: ScheduleitemsWhereInputArgument | null | undefined,
  itemId?: IntWhereInputArgument | null | undefined,
  missed?: BooleanWhereInputArgument | null | undefined,
  person?: PeopleWhereInputArgument | null | undefined,
  personId?: IntWhereInputArgument | null | undefined,
  responsible?: BooleanWhereInputArgument | null | undefined    
};
		
export type Scheduledays = {
  date: Date | null,
  event: (p?: {
    orderBy?: EventsOrderInputArgument | null | undefined,
    where?: EventsWhereInputArgument | null | undefined
  }) => Events,
  eventId: Int,
  id: Int,
  items: (p?: {
    limit?: Int | null | undefined,
    offset?: Int | null | undefined,
    orderBy?: ScheduleitemsOrderInputArgument | null | undefined,
    where?: ScheduleitemsWhereInputArgument | null | undefined
  }) => Scheduleitems[],
  label: String,
  planning: Boolean,
  sortOrder: Int,
  starts: (p?: {
    limit?: Int | null | undefined,
    offset?: Int | null | undefined,
    orderBy?: PersondaystartsOrderInputArgument | null | undefined,
    where?: PersondaystartsWhereInputArgument | null | undefined
  }) => Persondaystarts[]    
};
		
export type ScheduledaysOrderInputArgument = {
  date?: SortingParameter | null | undefined,
  eventId?: SortingParameter | null | undefined,
  id?: SortingParameter | null | undefined,
  label?: SortingParameter | null | undefined,
  planning?: SortingParameter | null | undefined,
  sortOrder?: SortingParameter | null | undefined    
};
		
export type ScheduledaysWhereInputArgument = {
  AND?: ScheduledaysWhereInputArgument[] | undefined,
  NOT?: ScheduledaysWhereInputArgument | null | undefined,
  OR?: ScheduledaysWhereInputArgument[] | undefined,
  date?: DateWhereInputArgument | null | undefined,
  event?: EventsWhereInputArgument | null | undefined,
  eventId?: IntWhereInputArgument | null | undefined,
  id?: IntWhereInputArgument | null | undefined,
  items?: ScheduleitemsWhereInputArgument | null | undefined,
  label?: StringWhereInputArgument | null | undefined,
  planning?: BooleanWhereInputArgument | null | undefined,
  sortOrder?: IntWhereInputArgument | null | undefined,
  starts?: PersondaystartsWhereInputArgument | null | undefined    
};
		
export type Scheduleitems = {
  arrivedAt: DateTime | null,
  arrivedBy: String | null,
  assignments: (p?: {
    limit?: Int | null | undefined,
    offset?: Int | null | undefined,
    orderBy?: ScheduleassignmentsOrderInputArgument | null | undefined,
    where?: ScheduleassignmentsWhereInputArgument | null | undefined
  }) => Scheduleassignments[],
  chore: Boolean,
  day: (p?: {
    orderBy?: ScheduledaysOrderInputArgument | null | undefined,
    where?: ScheduledaysWhereInputArgument | null | undefined
  }) => Scheduledays,
  dayId: Int,
  delayMinutes: Int,
  departedAt: DateTime | null,
  departedBy: String | null,
  endTime: String | null,
  event: (p?: {
    orderBy?: EventsOrderInputArgument | null | undefined,
    where?: EventsWhereInputArgument | null | undefined
  }) => Events,
  eventId: Int,
  fromLocation: (p?: {
    orderBy?: LocationsOrderInputArgument | null | undefined,
    where?: LocationsWhereInputArgument | null | undefined
  }) => Locations | null,
  fromLocationId: Int | null,
  id: Int,
  info: Boolean,
  location: (p?: {
    orderBy?: LocationsOrderInputArgument | null | undefined,
    where?: LocationsWhereInputArgument | null | undefined
  }) => Locations | null,
  locationId: Int | null,
  needed: Int | null,
  shuttleDetail: ShuttledetailEnum,
  sortOrder: Int,
  splitId: Int | null,
  teamInfo: Boolean,
  time: String | null,
  timeNote: String | null,
  title: String,
  updatedAt: DateTime | null,
  updatedBy: String | null,
  vehicle: (p?: {
    orderBy?: VehiclesOrderInputArgument | null | undefined,
    where?: VehiclesWhereInputArgument | null | undefined
  }) => Vehicles | null,
  vehicleId: Int | null    
};
		
export type ScheduleitemsOrderInputArgument = {
  arrivedAt?: SortingParameter | null | undefined,
  arrivedBy?: SortingParameter | null | undefined,
  chore?: SortingParameter | null | undefined,
  dayId?: SortingParameter | null | undefined,
  delayMinutes?: SortingParameter | null | undefined,
  departedAt?: SortingParameter | null | undefined,
  departedBy?: SortingParameter | null | undefined,
  endTime?: SortingParameter | null | undefined,
  eventId?: SortingParameter | null | undefined,
  fromLocationId?: SortingParameter | null | undefined,
  id?: SortingParameter | null | undefined,
  info?: SortingParameter | null | undefined,
  locationId?: SortingParameter | null | undefined,
  needed?: SortingParameter | null | undefined,
  shuttleDetail?: SortingParameter | null | undefined,
  sortOrder?: SortingParameter | null | undefined,
  splitId?: SortingParameter | null | undefined,
  teamInfo?: SortingParameter | null | undefined,
  time?: SortingParameter | null | undefined,
  timeNote?: SortingParameter | null | undefined,
  title?: SortingParameter | null | undefined,
  updatedAt?: SortingParameter | null | undefined,
  updatedBy?: SortingParameter | null | undefined,
  vehicleId?: SortingParameter | null | undefined    
};
		
export type ScheduleitemsWhereInputArgument = {
  AND?: ScheduleitemsWhereInputArgument[] | undefined,
  NOT?: ScheduleitemsWhereInputArgument | null | undefined,
  OR?: ScheduleitemsWhereInputArgument[] | undefined,
  arrivedAt?: DateTimeWhereInputArgument | null | undefined,
  arrivedBy?: StringWhereInputArgument | null | undefined,
  assignments?: ScheduleassignmentsWhereInputArgument | null | undefined,
  chore?: BooleanWhereInputArgument | null | undefined,
  day?: ScheduledaysWhereInputArgument | null | undefined,
  dayId?: IntWhereInputArgument | null | undefined,
  delayMinutes?: IntWhereInputArgument | null | undefined,
  departedAt?: DateTimeWhereInputArgument | null | undefined,
  departedBy?: StringWhereInputArgument | null | undefined,
  endTime?: StringWhereInputArgument | null | undefined,
  event?: EventsWhereInputArgument | null | undefined,
  eventId?: IntWhereInputArgument | null | undefined,
  fromLocation?: LocationsWhereInputArgument | null | undefined,
  fromLocationId?: IntWhereInputArgument | null | undefined,
  id?: IntWhereInputArgument | null | undefined,
  info?: BooleanWhereInputArgument | null | undefined,
  location?: LocationsWhereInputArgument | null | undefined,
  locationId?: IntWhereInputArgument | null | undefined,
  needed?: IntWhereInputArgument | null | undefined,
  shuttleDetail?: ShuttledetailEnum | null | undefined,
  sortOrder?: IntWhereInputArgument | null | undefined,
  splitId?: IntWhereInputArgument | null | undefined,
  teamInfo?: BooleanWhereInputArgument | null | undefined,
  time?: StringWhereInputArgument | null | undefined,
  timeNote?: StringWhereInputArgument | null | undefined,
  title?: StringWhereInputArgument | null | undefined,
  updatedAt?: DateTimeWhereInputArgument | null | undefined,
  updatedBy?: StringWhereInputArgument | null | undefined,
  vehicle?: VehiclesWhereInputArgument | null | undefined,
  vehicleId?: IntWhereInputArgument | null | undefined    
};
		
export type ScopeEnum = "event" | "project" | "year";
		
export type SendEntry = {
  confirmed?: Boolean | null | undefined,
  personId?: Int | null | undefined,
  plan?: String | null | undefined,
  recipient: String,
  slackId?: String | null | undefined,
  text: String    
};
		
export type ShuttledetailEnum = "all" | "driver" | "line" | "roles";
		
export type ShuttleslackEnum = "live" | "off" | "test";
		
export type SlackStatus = {
  age: String | null,
  connected: Boolean,
  team: String | null,
  user: String | null,
  workspace: String    
};
		
export type SlackUser = {
  id: String,
  label: String,
  realName: String    
};
		
export type SortingParameter = "asc" | "desc";
		
export type SplitPartInput = {
  driverIds?: Int[] | undefined,
  personIds?: Int[] | undefined,
  vehicleId: Int    
};
		
export type String = string;
		
export type StringArrayWhereInputArgument = {
  AND?: StringArrayWhereInputArgument[] | undefined,
  NOT?: StringArrayWhereInputArgument | null | undefined,
  OR?: StringArrayWhereInputArgument[] | undefined,
  arrayContained?: String[] | undefined,
  arrayContains?: String[] | undefined,
  arrayOverlaps?: String[] | undefined,
  eq?: String[] | undefined,
  in?: String[] | undefined,
  isNotNull?: Boolean | null | undefined,
  isNull?: Boolean | null | undefined,
  ne?: String[] | undefined,
  notIn?: String[] | undefined    
};
		
export type StringWhereInputArgument = {
  AND?: StringWhereInputArgument[] | undefined,
  NOT?: StringWhereInputArgument | null | undefined,
  OR?: StringWhereInputArgument[] | undefined,
  arrayContained?: String[] | undefined,
  arrayContains?: String[] | undefined,
  arrayOverlaps?: String[] | undefined,
  eq?: String | null | undefined,
  gt?: String | null | undefined,
  gte?: String | null | undefined,
  ilike?: String | null | undefined,
  in?: String[] | undefined,
  isNotNull?: Boolean | null | undefined,
  isNull?: Boolean | null | undefined,
  like?: String | null | undefined,
  lt?: String | null | undefined,
  lte?: String | null | undefined,
  ne?: String | null | undefined,
  notIlike?: String | null | undefined,
  notIn?: String[] | undefined,
  notLike?: String | null | undefined    
};
		
export type Subscription = {
  dataChanged: Boolean,
  edition: (p: {
    id: ID
  }) => Editions,
  editions: (p?: {
    limit?: Int | null | undefined,
    offset?: Int | null | undefined,
    orderBy?: EditionsOrderInputArgument | null | undefined,
    where?: EditionsWhereInputArgument | null | undefined
  }) => Editions[]    
};
		
export type Vehicles = {
  availableFrom: String | null,
  availableUntil: String | null,
  event: (p?: {
    orderBy?: EventsOrderInputArgument | null | undefined,
    where?: EventsWhereInputArgument | null | undefined
  }) => Events,
  eventId: Int,
  icon: String,
  id: Int,
  items: (p?: {
    limit?: Int | null | undefined,
    offset?: Int | null | undefined,
    orderBy?: ScheduleitemsOrderInputArgument | null | undefined,
    where?: ScheduleitemsWhereInputArgument | null | undefined
  }) => Scheduleitems[],
  name: String,
  plate: String | null,
  seats: Int    
};
		
export type VehiclesOrderInputArgument = {
  availableFrom?: SortingParameter | null | undefined,
  availableUntil?: SortingParameter | null | undefined,
  eventId?: SortingParameter | null | undefined,
  icon?: SortingParameter | null | undefined,
  id?: SortingParameter | null | undefined,
  name?: SortingParameter | null | undefined,
  plate?: SortingParameter | null | undefined,
  seats?: SortingParameter | null | undefined    
};
		
export type VehiclesWhereInputArgument = {
  AND?: VehiclesWhereInputArgument[] | undefined,
  NOT?: VehiclesWhereInputArgument | null | undefined,
  OR?: VehiclesWhereInputArgument[] | undefined,
  availableFrom?: StringWhereInputArgument | null | undefined,
  availableUntil?: StringWhereInputArgument | null | undefined,
  event?: EventsWhereInputArgument | null | undefined,
  eventId?: IntWhereInputArgument | null | undefined,
  icon?: StringWhereInputArgument | null | undefined,
  id?: IntWhereInputArgument | null | undefined,
  items?: ScheduleitemsWhereInputArgument | null | undefined,
  name?: StringWhereInputArgument | null | undefined,
  plate?: StringWhereInputArgument | null | undefined,
  seats?: IntWhereInputArgument | null | undefined    
};
		
export const defaultOptions: ConstructorParameters<Client>[0] = {
  url: "/api/graphql",
  fetchSubscriptions: true,
  exchanges: [cacheExchange({ schema }), nativeDateExchange, fetchExchange],
  fetchOptions: {
    credentials: "include",
  },
  requestPolicy: "cache-and-network",
}

export const client = {
  /**
   * A query and subscription combination. First queries and if exists, also subscribes to a subscription of the same name.
   * Combines the results of both, so the result is first the query result and then live updates from the subscription.
   * Assumes that the query and subscription return the same fields as per default when using the rumble query helpers.
   * If no subscription with the same name exists, this will just be a query.
   *
   * Internally, this does some magic to make the data reactive with Svelte's reactivity system. But it can be used with other frameworks as well.
   */
  liveQuery: makeLiveQuery<Query, false>({
	  urqlClient,
	  availableSubscriptions: new Set(["dataChanged", "edition", "editions"]),
		schema,
  }),
  /**
   * A mutation that can be used to e.g. create, update or delete data.
   */
  mutate: makeMutation<Mutation>({
	  urqlClient,
		schema,
  }),
  /**
   * A continuous stream of results that updates when the server sends new data.
   */
  subscribe: makeSubscription<Subscription>({
	  urqlClient,
		schema,
  }),
  /**
   * A one-time fetch of data.
   */
  query: makeQuery<Query, false>({
	  urqlClient,
		schema,
  }),
}