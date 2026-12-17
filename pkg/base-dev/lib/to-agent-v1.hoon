::  to-agent-v1: an agent written against +v1-live, as one of version 1
::
::    usage: %-(to-agent-v1 your-agent), outermost
::
::    what the agent is given is converted from hoon 136's vases to this
::    kelvin's, and what it produces back.  an agent compiled by this
::    kelvin is tagged by this, not by :-  %agent-v1.
::
|=  inner=form:agent:gall
^-  agent:gall:v1:gall
=/  w  agent-v1-live
:-  %agent-v1
|_  =bowl:gall:v1:gall
+*  this  .
    ag    ~(. inner (bowl:w bowl))
++  on-init
  =^  caz  inner  on-init:ag
  [(turn caz card:w) this]
::
++  on-save  (vase-down on-save:ag)
::
++  on-load
  |=  old=vase:h136
  =^  caz  inner  (on-load:ag (vase-up old))
  [(turn caz card:w) this]
::
++  on-poke
  |=  [=mark v=vase:h136]
  =^  caz  inner  (on-poke:ag mark (vase-up v))
  [(turn caz card:w) this]
::
++  on-watch
  |=  =path
  =^  caz  inner  (on-watch:ag path)
  [(turn caz card:w) this]
::
++  on-leave
  |=  =path
  =^  caz  inner  (on-leave:ag path)
  [(turn caz card:w) this]
::
++  on-peek
  |=  =path
  (peek:w (on-peek:ag path))
::
++  on-agent
  |=  [=wire =sign:agent:gall:v1:gall]
  =^  caz  inner  (on-agent:ag wire (sign:w sign))
  [(turn caz card:w) this]
::
++  on-arvo
  |=  [=wire gift=gift-user-v1:gall:v1:gall]
  =^  caz  inner  (on-arvo:ag wire (gift:w gift))
  [(turn caz card:w) this]
::
++  on-fail
  |=  [=frag:agent:gall cal=call:agent:gall:v1:gall]
  =^  caz  inner  (on-fail:ag frag (call:w cal))
  [(turn caz card:w) this]
--
