from __future__ import annotations

from toffee import Bundle
from toffee.bundle import DummySignal, Signal, SignalList

from .backend import (
    BackendCfVecBundle,
    BackendFromFtqBundle,
    BackendFromIfuBundle,
    BackendStatusBundle,
    BackendToFtqBundle,
    BackendToIBufBundle,
    BackendWfiBundle,
)
from .csr import CSRControlBundle, TlbCsrBundle
from .dft import DFTControlBundle
from .frontend import ClockResetBundle, EccErrorBundle, SoftPrefetchBundle
from .icache import ICacheBundle, ICacheControlBundle
from .ptw import PTWBundle
from .performance import FrontendPerformanceBundle
from .uncache import UncacheBundle


def _dut_pin_if_present(dut, signal_name: str):
    if dut is None:
        return None
    backing = getattr(dut, "_signals", None)
    if isinstance(backing, dict):
        pin = backing.get(str(signal_name))
        if pin is not None:
            return pin
        pin = vars(dut).get(str(signal_name))
        if pin is not None:
            return pin
        if getattr(dut, "_is_fake_frontend_dut", False):
            return None
        return None
    getter = getattr(dut, "GetInternalSignal", None)
    if callable(getter):
        try:
            pin = getter(str(signal_name))
        except Exception:
            pin = None
        if pin is not None:
            return pin
    return getattr(dut, str(signal_name), None)


def _dut_pin_optional(dut, signal_name: str):
    pin = _dut_pin_if_present(dut, signal_name)
    return DummySignal() if pin is None else pin


def _dut_pin_required(dut, signal_name: str, bundle_type: type[Bundle]):
    bundle_name = bundle_type.__name__
    if dut is None:
        raise AttributeError(f"{bundle_name} requires DUT pin '{signal_name}', but dut is None")
    try:
        pin = getattr(dut, str(signal_name))
    except AttributeError as exc:
        raise AttributeError(f"{bundle_name} requires DUT pin '{signal_name}'") from exc
    if pin is None:
        raise AttributeError(f"{bundle_name} requires DUT pin '{signal_name}'")
    return pin


def _signal_candidates(bundle_type: type[Bundle], attr_name: str) -> tuple[str, ...]:
    bindings = getattr(bundle_type, "SIGNAL_BINDINGS", {})
    candidates = getattr(bundle_type, "SIGNAL_CANDIDATES", {})
    names = candidates.get(attr_name, (bindings.get(attr_name, attr_name),))
    return tuple(dict.fromkeys(str(name) for name in names))


def _bind_bundle_member(value, dut, *, bundle_type: type[Bundle], required: bool) -> None:
    if isinstance(value, SignalList):
        for idx, signal_name in enumerate(value.names):
            value.signals[idx] = (
                _dut_pin_required(dut, signal_name, bundle_type)
                if required
                else _dut_pin_optional(dut, signal_name)
            )
        return
    if isinstance(value, list):
        for item in value:
            _bind_bundle_member(item, dut, bundle_type=bundle_type, required=required)


def _bind_bundle(bundle_type: type[Bundle], dut, *, required: bool):
    bundle = bundle_type()
    signal_bindings = getattr(bundle_type, "SIGNAL_BINDINGS", {})
    absent_optional_members = set()
    for group in getattr(bundle_type, "OPTIONAL_SIGNAL_GROUPS", ()):
        names = [
            name
            for member in group
            for name in (
                getattr(bundle, member).names
                if isinstance(getattr(bundle, member), SignalList)
                else (signal_bindings.get(member, member),)
            )
        ]
        if not any(getattr(dut, name, None) is not None for name in names):
            absent_optional_members.update(group)

    fake_dut_candidates = (
        getattr(bundle_type, "SIGNAL_CANDIDATES_FAKE_DUT", {})
        if getattr(dut, "_is_fake_frontend_dut", False)
        else {}
    )
    for attr_name in dir(bundle):
        if attr_name.startswith("_"):
            continue
        attr_value = getattr(bundle, attr_name)
        if isinstance(attr_value, Signal):
            candidates = fake_dut_candidates.get(attr_name)
            if candidates is None:
                candidates = _signal_candidates(bundle_type, attr_name)
            signal_name = next(
                (name for name in candidates if _dut_pin_if_present(dut, name) is not None),
                candidates[0],
            )
            setattr(
                bundle,
                attr_name,
                _dut_pin_required(dut, signal_name, bundle_type)
                if required and attr_name not in absent_optional_members
                else _dut_pin_optional(dut, signal_name),
            )
            continue
        _bind_bundle_member(
            attr_value,
            dut,
            bundle_type=bundle_type,
            required=required and attr_name not in absent_optional_members,
        )
    return bundle


def bind_bundle_required(bundle_type: type[Bundle], dut):
    """Bind a bundle onto a DUT-like object and fail if any required pin is missing."""
    return _bind_bundle(bundle_type, dut, required=True)


def bind_bundle_optional(bundle_type: type[Bundle], dut):
    """Bind a bundle onto any DUT-like object with best-effort optional pins."""
    return _bind_bundle(bundle_type, dut, required=False)


__all__ = [
    "BackendCfVecBundle",
    "BackendFromFtqBundle",
    "BackendFromIfuBundle",
    "BackendStatusBundle",
    "BackendToFtqBundle",
    "BackendToIBufBundle",
    "BackendWfiBundle",
    "CSRControlBundle",
    "ClockResetBundle",
    "DFTControlBundle",
    "EccErrorBundle",
    "FrontendPerformanceBundle",
    "ICacheBundle",
    "ICacheControlBundle",
    "PTWBundle",
    "SoftPrefetchBundle",
    "TlbCsrBundle",
    "UncacheBundle",
    "bind_bundle_optional",
    "bind_bundle_required",
]
